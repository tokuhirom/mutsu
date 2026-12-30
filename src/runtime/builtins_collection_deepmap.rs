use super::element_callback::ElementSlot;
use super::quanthash_map::{WeightMap, quanthash_hyper_kind};
use super::*;
use crate::gc::Gc;
use crate::value::{HashData, ValueView};

/// The `Hash` a `*map` call builds from `src`'s mapped values. An object hash
/// (`my %h{Any}`, or what `categorize` returns) is keyed by `.WHICH` strings with
/// the real keys in `original_keys`, so the result carries both over; a bare
/// `ValueMap` would surface the `Str|a` internal keys.
// Cost: O(1) beyond the clone of `original_keys`, O(k), k = keys of an object hash.
fn mapped_hash(src: &Gc<HashData>, result: ValueMap) -> Gc<HashData> {
    let mut data = HashData::from(result);
    data.key_type = src.key_type.clone();
    data.original_keys = src.original_keys.clone();
    // The copy of a `Map` is a `Map`, and one of a typed hash keeps its type.
    data.value_type = src.value_type.clone();
    data.declared_type = src.declared_type.clone();
    Value::hash_arc(data)
}

/// Whether `src` is a `Map`, whose values have no container of their own.
// Cost: O(1).
fn is_map(src: &HashData) -> bool {
    src.declared_type.as_deref() == Some("Map")
}

/// An element of an `Array` or a `Hash` of type `of` that is assigned `Nil`
/// holds the type object of its type.
// Cost: O(n), n = values.
fn vacate_nils<'v>(values: impl Iterator<Item = &'v mut Value>, of: Option<&str>) {
    for value in values.filter(|value| value.is_nil()) {
        *value = crate::vm::vacant_element(of);
    }
}

/// `mapped` as the value the copy of `src` stores: a `Hash` gives it an
/// element container, a `Map` does not.
// Cost: O(1).
fn mapped_hash_value(src: &HashData, mapped: Value) -> Value {
    if is_map(src) {
        mapped.deitemize_element()
    } else {
        mapped.itemize_for_hash_element()
    }
}

/// The elements of a `Slip` as a List: `slip(1, 2).deepmap(&f)` maps each of
/// them, and `None` for any other value.
// Cost: O(n), n = elements.
fn slip_as_list(target: &Value) -> Option<Value> {
    match target.view() {
        ValueView::Slip(items) => Some(Value::array(items.to_vec())),
        _ => None,
    }
}

/// A mapped List as the `Slip` its source was.
// Cost: O(n), n = elements.
pub(crate) fn list_as_slip(mapped: Value) -> Value {
    Value::slip(crate::runtime::value_to_list(&mapped))
}

/// A `Range` is `Iterable`, so the `*map` family descends into it exactly as it
/// descends into a `List`: `(1..4).deepmap(*+1)` is `(2 4 6 8)`, and a nested
/// one itemizes like a List sublist — `(1, (2..3)).deepmap(*+1)` is
/// `(2, $(3, 4))`. mutsu keeps ranges out of the `Array` view variant, so
/// without this every arm below treats a range as a *leaf* and hands the whole
/// Range to the block, which silently answers a Range (`2..8`) instead of
/// calling the block per element.
/// Is this `Array`/`Hash` element a deepmap *leaf* (hand it to the block) or a
/// container to descend into?
///
/// ADR-0040 slices 1-2: a `Range`/`Seq` stored as a real `Array`/`Hash` element
/// is itemized as `Scalar(inner)`, so the test has to see through the element's
/// own itemization — the question is what the value IS, not whether it sits in
/// a container. Without this, `%(a => 1, b => (2..3)).deepmap(*+1)` treats the
/// Range as a leaf and answers `{:a(2), :b(3..4)}` where raku answers
/// `{:a(2), :b($(3, 4))}`. (An itemized `Array`/`Hash` element needs no
/// unwrapping: its itemization is a kind/flag, so it still matches the
/// `ValueView::Array`/`ValueView::Hash` arms.) The *result*'s itemization is
/// decided separately, by `deepmap_iterate_inner`'s `itemize_result`.
fn deepmap_element_is_leaf(v: &Value) -> bool {
    let v = v.descalarize();
    v.with_deref(|v| {
        let v = v.descalarize();
        !v.is_range()
            && !matches!(
                v.view(),
                ValueView::Package(_)
                    | ValueView::Array(..)
                    | ValueView::Seq(_)
                    | ValueView::Hash(_)
            )
    })
}

fn range_as_list(value: &Value) -> Option<Value> {
    value
        .is_range()
        .then(|| Value::array(crate::runtime::utils::value_to_list(value)))
}

/// The positional captures of a `Match`, the list it is to `deepmap`,
/// `duckmap` and `nodemap`; `None` for any other value.
// Cost: O(p), p = its positional captures.
fn capture_list(value: &Value) -> Option<Value> {
    value
        .is_match_instance()
        .then(|| value.match_list_view())
}

impl Interpreter {
    /// `cross(@a, @b, ...)` — Cartesian product of lists.
    /// With `with => &op`, applies the operator to each pair instead of making tuples.
    ///
    /// Cost: O(n * prod e_i), e_i = elements of the i-th of n lists: every
    /// n-tuple is materialized (and each partial tuple re-cloned per level)
    /// before any is returned. With an unbounded list the result is a lazy
    /// stage costing O(n) pulls per tuple produced.
    pub(super) fn builtin_cross(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        let mut lists: Vec<Vec<Value>> = Vec::new();
        let mut with_func: Option<Value> = None;

        // An unbounded list (infinite Range, lazy list) makes the product
        // infinite: stream it through a lazy `PipeAdaptor::Cross` stage
        // instead of materializing the operand (#9159).
        if args.iter().any(crate::vm::is_infinite_operand) {
            let mut columns = Vec::new();
            for arg in &args {
                match arg.view() {
                    ValueView::Pair(k, v) if k.as_str() == "with" => with_func = Some(v.clone()),
                    _ => columns.push(arg.clone()),
                }
            }
            crate::value::lazy_iterator_use::own_lazy_operands(&mut columns)?;
            let combine = match with_func {
                Some(func) => crate::value::RowCombine::With { func },
                None => crate::value::RowCombine::List,
            };
            if let Some(pipe) = Self::lazy_cross_pipe(&columns, combine) {
                return Ok(pipe);
            }
            with_func = None;
        }

        // The rows of a plain `cross` hold the elements' containers, as those
        // of `X` do; a `with` routine gets them when it may write them.
        let element_cells = args.iter().all(|arg| {
            !matches!(arg.view(), ValueView::Pair(k, v)
                if k.as_str() == "with" && !Self::combiner_needs_element_cells(v))
        });
        for arg in &args {
            match arg.view() {
                ValueView::Pair(k, v) if k.as_str() == "with" => {
                    with_func = Some(v.clone());
                }
                _ => {
                    // Each argument is iterated as-is: a one-element list
                    // holding a list (`[(0, 1),]`) contributes that list as
                    // its single element.
                    let cells = element_cells
                        .then(|| Self::zip_column_element_cells(arg))
                        .flatten();
                    lists.push(match cells {
                        Some(cells) => cells,
                        None if arg.is_quanthash()
                            || crate::vm::is_uniterable_list(arg) =>
                        {
                            vec![arg.clone()]
                        }
                        None => super::utils::value_to_list(arg),
                    });
                }
            }
        }

        // `cross(+lol)`'s single-argument rule: one positional argument is
        // itself the list of lists (`cross(%h<>:v.map: *.flat)`).
        if lists.len() == 1 {
            let only = lists.pop().unwrap_or_default();
            lists = only.iter().map(super::utils::value_to_list).collect();
        }

        if lists.is_empty() {
            return Ok(Value::seq(vec![]));
        }

        // Compute Cartesian product iteratively
        let mut result: Vec<Vec<Value>> = vec![vec![]];
        for list in &lists {
            let mut new_result = Vec::new();
            for combo in &result {
                for item in list {
                    let mut new_combo = combo.clone();
                    new_combo.push(item.clone());
                    new_result.push(new_combo);
                }
            }
            result = new_result;
        }

        // Apply `with` function or create tuples. `cross` returns a Seq (so
        // `.^name` is Seq, `.raku` shows `.Seq`), matching Rakudo and the `X`
        // metaop.
        if let Some(func) = with_func {
            let mut final_result = Vec::new();
            for combo in result {
                let val = self.zip_with_combine_row(&func, combo)?;
                final_result.push(val);
            }
            Ok(Value::seq(final_result))
        } else {
            // Return as list of lists (tuples)
            let tuples: Vec<Value> = result.into_iter().map(Value::array).collect();
            Ok(Value::seq(tuples))
        }
    }

    /// The `rotor` **subroutine** (`Type/List.rakudoc`: "From language version
    /// 6.e onward, there is also a subroutine `rotor`"). Its signature puts the
    /// list LAST and the cycle spec first —
    /// `rotor(**@cycle, \thing, Bool() :$partial)` — so it is exactly
    /// `thing.rotor(@cycle, :$partial)` with the arguments rotated. Delegating
    /// to the `.rotor` method keeps one implementation of the cycle semantics
    /// (`Pair` gaps/overlaps, cycling, `:partial`).
    ///
    /// Rakudo gates it on `use v6.e.PREVIEW`; without the pragma a bare `rotor`
    /// is an undeclared routine. mutsu applies the same gate here, at the call.
    /// The `snitch` **subroutine** (`Type/Any.rakudoc`:
    /// `multi snitch(\snitchee)` / `multi snitch(&snitcher, \snitchee)`), the
    /// sub form of the `.snitch` debugging probe. The snitchee is the LAST
    /// argument so the feed operator reads naturally
    /// (`(1..3).Seq ==> snitch() ==> map(*+2)`); an optional leading `Callable`
    /// replaces the default `note` logger. Delegates to `.snitch` so there is
    /// one implementation, including the 6.e gate.
    pub(super) fn builtin_snitch(&mut self, raw_args: &[Value]) -> Result<Value, RuntimeError> {
        if !crate::parser::current_language_version().starts_with("6.e") {
            return Err(RuntimeError::new(
                "Undeclared routine: snitch -- the snitch subroutine needs `use v6.e.PREVIEW`",
            ));
        }
        let Some((snitchee, rest)) = raw_args.split_last() else {
            return Err(RuntimeError::new(
                "Too few positionals passed to 'snitch'; expected 1 or 2 arguments but got 0",
            ));
        };
        match self.dispatch_snitch(snitchee, rest) {
            Some(result) => result,
            // Unreachable: the 6.e gate above already passed, which is the only
            // reason `dispatch_snitch` declines.
            None => Ok(snitchee.clone()),
        }
    }

    pub(super) fn builtin_rotor(&mut self, raw_args: &[Value]) -> Result<Value, RuntimeError> {
        if !crate::parser::current_language_version().starts_with("6.e") {
            return Err(RuntimeError::new(
                "Undeclared routine: rotor -- the rotor subroutine needs `use v6.e.PREVIEW`",
            ));
        }
        let mut partial: Option<Value> = None;
        let mut positional: Vec<Value> = Vec::with_capacity(raw_args.len());
        for arg in raw_args {
            let named_partial = match arg.view() {
                ValueView::Pair(key, value) if key == "partial" => Some(value.clone()),
                ValueView::ValuePair(key, value) if key.to_string_value() == "partial" => {
                    Some(value.clone())
                }
                _ => None,
            };
            match named_partial {
                Some(value) => partial = Some(value),
                None => positional.push(arg.clone()),
            }
        }
        let Some(thing) = positional.pop() else {
            return Err(RuntimeError::new(
                "Calling rotor() will never work with declared signature (**@cycle, \\thing, Bool() :$partial)",
            ));
        };
        if positional.is_empty() {
            return Err(RuntimeError::new(
                "Calling rotor(\\thing) will never work with declared signature (**@cycle, \\thing, Bool() :$partial)",
            ));
        }
        if let Some(partial) = partial {
            positional.push(Value::pair("partial".to_string(), partial));
        }
        self.call_method_with_values(thing, "rotor", positional)
    }

    /// Cost: O(sum e_i), e_i = elements of the i-th stream (each copied into a
    /// Vec, then every round built eagerly). With an unbounded stream the
    /// result is a lazy stage costing O(n) pulls per round, n = streams.
    pub(crate) fn builtin_roundrobin(&self, raw_args: &[Value]) -> Result<Value, RuntimeError> {
        // Split off the `:slip` adverb (a `slip => Bool` named arg); the rest are
        // the lists-of-lists streams. With `:slip`, the tuples are concatenated
        // into one flat Seq instead of a Seq of tuples.
        let mut slip = false;
        let mut positional: Vec<Value> = Vec::with_capacity(raw_args.len());
        for a in raw_args {
            match a.view() {
                ValueView::Pair(k, v) if k == "slip" => slip = v.truthy(),
                ValueView::ValuePair(k, v) if k.to_string_value() == "slip" => slip = v.truthy(),
                _ => positional.push(a.clone()),
            }
        }
        let args = &positional[..];
        if args.is_empty() {
            return Ok(Value::seq(Vec::new()));
        }

        // Implement Raku's single-arg rule (+@lol): when called with a single
        // iterable arg, iterate it to get the list of streams.
        let effective_args: Vec<Value> = if args.len() == 1 {
            match args[0].view() {
                // The numbers of a `Range` are columns of one row (`zip(1..4)`).
                _ if args[0].is_range() => crate::runtime::utils::value_to_list(&args[0]),
                ValueView::Array(_items, kind) if kind.is_itemized() => args.to_vec(),
                ValueView::Array(items, _) => Self::columns_of_one_array(&args[0])
                    .unwrap_or_else(|| items.iter().cloned().collect()),
                ValueView::Seq(items) => items.iter().cloned().collect(),
                ValueView::Slip(items) => items.iter().cloned().collect(),
                _ => args.to_vec(),
            }
        } else {
            args.to_vec()
        };

        if effective_args.is_empty() {
            return Ok(Value::seq(Vec::new()));
        }
        // An `Array` with a lazy tail is a stream of its elements: its lazy
        // view, not its reified prefix alone (ADR-19760, #20142).
        let mut effective_args: Vec<Value> = effective_args
            .into_iter()
            .map(|a| Self::lazy_array_view(&a.deref_container()).unwrap_or(a))
            .collect();
        crate::value::lazy_iterator_use::own_lazy_operands(&mut effective_args)?;

        let stream_items = |arg: &Value| -> Vec<Value> {
            match arg.view() {
                ValueView::Capture { positional, named }
                    if named.is_empty() && positional.len() == 1 =>
                {
                    vec![arg.clone()]
                }
                ValueView::Array(_items, kind) if kind.is_itemized() => vec![arg.clone()],
                ValueView::Array(items, _) => Self::zip_column_element_cells(arg)
                    .unwrap_or_else(|| items.iter().cloned().collect()),
                ValueView::Seq(items) => items.iter().cloned().collect(),
                ValueView::Slip(items) => items.iter().cloned().collect(),
                ValueView::Range(a, b) => (a..=b).map(Value::int).collect(),
                ValueView::RangeExcl(a, b) => (a..b).map(Value::int).collect(),
                _ if arg.is_range() => crate::runtime::utils::value_to_list(arg),
                _ => vec![arg.clone()],
            }
        };
        // An unbounded stream (an infinite Range, a lazy list) is pulled one
        // element per round by a lazy `PipeAdaptor::Roundrobin` stage (#9159);
        // expanding `1..*` here used to overflow the Vec capacity.
        if effective_args.iter().any(|a| {
            crate::vm::is_unbounded_operand(a) && !matches!(a.view(), ValueView::Array(..))
        }) {
            let streams = effective_args
                .iter()
                .map(|arg| {
                    if crate::vm::is_unbounded_operand(arg)
                        && !matches!(arg.view(), ValueView::Array(..))
                    {
                        arg.clone()
                    } else {
                        Value::array(stream_items(arg))
                    }
                })
                .collect();
            return Ok(Self::lazy_roundrobin_pipe(streams, slip));
        }
        let streams: Vec<Vec<Value>> = effective_args.iter().map(stream_items).collect();

        let mut indices = vec![0usize; streams.len()];
        let mut rounds = Vec::new();
        loop {
            let mut tuple = Vec::new();
            let mut progressed = false;
            for (i, stream) in streams.iter().enumerate() {
                if indices[i] < stream.len() {
                    tuple.push(stream[indices[i]].clone());
                    indices[i] += 1;
                    progressed = true;
                }
            }
            if !progressed {
                break;
            }
            rounds.push(Value::array(tuple));
        }

        if slip {
            let flat: Vec<Value> = rounds
                .iter()
                .flat_map(|r| match r.view() {
                    // Rakudo slips the values here, not their containers.
                    ValueView::Array(items, _) => items
                        .iter()
                        .map(Value::deref_container)
                        .collect::<Vec<_>>(),
                    _ => vec![r.clone()],
                })
                .collect();
            return Ok(Value::seq(flat));
        }
        Ok(Value::seq(rounds))
    }

    /// [`crate::runtime::builtins_collection_deepmap::single_item_as_list`] for the method forms, which also see a
    /// type object: it is one item too, wrapped in an `Array` when the type is
    /// `Array` or a subclass of it and in a `List` otherwise, as Rakudo's
    /// `Array.deepmap(&op)` is `[op(Array)]` and `Int.deepmap(&op)` is
    /// `(op(Int),)`.
    // Cost: O(1), plus an MRO lookup for a type object.
    pub(crate) fn single_item_result(&mut self, target: &Value, mapped: Value) -> Value {
        if let ValueView::Package(name) = target.descalarize().view() {
            let array = crate::sym!("Array");
            let is_array = name == crate::sym!("Array") || self.types.class_mro(name.as_str()).contains(&array);
            return if is_array {
                Value::real_array(vec![mapped])
            } else {
                Value::array(vec![mapped])
            };
        }
        single_item_as_list(target, mapped)
    }


    /// `duckmap(&block, \obj)` — apply block to each element; on type mismatch
    /// descend recursively into iterables, or return the element unchanged.
    pub(super) fn builtin_duckmap(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.len() < 2 {
            return Err(RuntimeError::new("duckmap requires a block and an object"));
        }
        let block = args[0].clone();
        let obj = args[1].clone();
        self.duckmap_checked(&block, &obj)
    }

    /// `duckmap` with [`Self::check_single_parameter`].
    // Cost: O(p), p = the callable's parameters, then [`Self::duckmap_iterate`].
    pub(crate) fn duckmap_checked(
        &mut self,
        block: &Value,
        target: &Value,
    ) -> Result<Value, RuntimeError> {
        self.check_single_parameter(".duckmap", block)?;
        if let Some(mapped) = self.map_quanthash_weights(block, target, WeightMap::Duck) {
            return mapped;
        }
        if let Some(list) = slip_as_list(target) {
            return self.duckmap_iterate(block, &list).map(list_as_slip);
        }
        let list = capture_list(target);
        self.duckmap_iterate(block, list.as_ref().unwrap_or(target))
    }

    /// `deepmap(&block, \obj)` — apply block to every leaf element, preserving structure.
    pub(super) fn builtin_deepmap(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.len() < 2 {
            return Err(RuntimeError::new("deepmap requires a block and an object"));
        }
        let block = args[0].clone();
        let obj = args[1].clone();
        self.deepmap_iterate(&block, &obj)
    }

    pub(super) fn builtin_nodemap(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.len() < 2 {
            return Err(RuntimeError::new("nodemap requires a block and an object"));
        }
        let block = args[0].clone();
        let obj = args[1].clone();
        self.nodemap_checked(&block, &obj)
    }

    /// `nodemap` with [`Self::check_single_parameter`].
    // Cost: O(p), p = the callable's parameters, then [`Self::nodemap_iterate`].
    pub(crate) fn nodemap_checked(
        &mut self,
        block: &Value,
        target: &Value,
    ) -> Result<Value, RuntimeError> {
        self.check_single_parameter(".nodemap", block)?;
        if let Some(mapped) = self.map_quanthash_weights(block, target, WeightMap::Node) {
            return mapped;
        }
        let list = slip_as_list(target).or_else(|| capture_list(target));
        self.nodemap_iterate(block, list.as_ref().unwrap_or(target))
    }

    /// Rakudo's check that the callable `method` applies to each element takes
    /// one argument: a `count` above 1 (`-> $a, $b? {}`, `&atan2`) dies before
    /// any element is visited. A slurpy callable (count `Inf`) is fine.
    // Cost: O(p), p = the callable's parameters.
    fn check_single_parameter(&mut self, method: &str, block: &Value) -> Result<(), RuntimeError> {
        if let Some(Ok(count)) = self.code_arity_count(block, crate::runtime::ArityCount::Count)
            && let Some(count) = count.as_int()
            && count > 1
        {
            return Err(RuntimeError::new(format!(
                "{method} only supports Callables with a single parameter, got {count}"
            )));
        }
        Ok(())
    }

    /// A gather / lazy pipeline (`gather {..}.grep(..)`) is an iterable
    /// receiver of `deepmap`/`duckmap`/`nodemap`: walk its elements instead of
    /// handing the list to the block as one opaque value. Returns the forced
    /// elements as a Seq, or `None` for any other receiver.
    // Cost: O(e) forcing the lazy list, e = elements it yields.
    fn forced_lazy_receiver(&mut self, target: &Value) -> Result<Option<Value>, RuntimeError> {
        if let ValueView::LazyList(ll) = target.view() {
            let ll = ll.clone();
            let items = self.force_lazy_list_bridge(&ll)?;
            return Ok(Some(Value::seq(items)));
        }
        Ok(None)
    }

    /// Iterate over the elements of a value, applying duckmap to each.
    /// This is the entry point for both the method and function forms.
    /// Cost: O(t) block calls/visits, t = nodes of the structure (each node is
    /// tried once and recursed into only when the block does not accept it).
    pub(crate) fn duckmap_iterate(
        &mut self,
        block: &Value,
        target: &Value,
    ) -> Result<Value, RuntimeError> {
        if let Some(list) = range_as_list(target) {
            return self.duckmap_iterate(block, &list);
        }
        if let Some(seq) = self.forced_lazy_receiver(target)? {
            return self.duckmap_iterate(block, &seq);
        }
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        match target.view() {
            ValueView::Array(items, kind) => {
                // A descended-into sublist is itemized only when its parent is
                // a List, not a real Array — the same rule deepmap applies:
                // `(1, [2,3]).duckmap(-> Int $x {...})` -> `(10, $[20, 30])`
                // but `[1, [2,3]].duckmap(...)` -> `[10, [20, 30]]`.
                let child_itemize = !kind.is_real_array();
                let mut result = Vec::new();
                let live = crate::vm::LiveItems::of_node(&items, kind);
                for (i, item) in (0..).map_while(|i| Some((i, live.get(i)?))) {
                    let slot = ElementSlot::of_item(&live, i);
                    match self.duckmap_element(block, &item, child_itemize, slot) {
                        Ok(v) => push_duckmapped(&mut result, v),
                        Err(e) if e.is_own_next() => continue,
                        Err(e) if e.is_own_last() => break,
                        Err(e) => return Err(e),
                    }
                }
                if !kind.is_real_array() {
                    return Ok(Value::array(result));
                }
                self.duckmapped_array(target, result)
            }
            ValueView::Seq(items) => {
                let mut result = Vec::new();
                for item in items.iter() {
                    match self.duckmap_element(block, item, true, ElementSlot::Value) {
                        Ok(v) => push_duckmapped(&mut result, v),
                        Err(e) if e.is_own_next() => continue,
                        Err(e) if e.is_own_last() => break,
                        Err(e) => return Err(e),
                    }
                }
                // duckmap on a Seq returns a List (rakudo:
                // `(...).Seq.duckmap(...).WHAT` is `List`).
                Ok(Value::array(result))
            }
            ValueView::Hash(map) => {
                if is_map(&map) {
                    return Err(super::quanthash_map::immutable_result_error("Map"));
                }
                let mut result = ValueMap::default();
                for (k, v) in &hash_entries(&map) {
                    match self.duckmap_element(block, v, true, ElementSlot::of_key(&map, k)) {
                        Ok(mapped) => {
                            // The result is a real Hash, so each value goes in
                            // as a Hash element does (a raw Boolean renders
                            // `:a(Bool::True)`, not the Pair shorthand `:a`).
                            result.insert(k.clone(), mapped_hash_value(&map, mapped));
                        }
                        Err(e) if e.is_own_next() => continue,
                        Err(e) if e.is_own_last() => break,
                        Err(e) => return Err(e),
                    }
                }
                self.checked_mapped_hash(&map, result)
            }
            // Single non-iterable value: try the block on it directly
            _ => self.duckmap_element(block, target, false, ElementSlot::Value),
        }
    }

    /// The array `.duckmap` of the array `source` answers: a new one of its
    /// type and shape that holds `result`. The slots of a native array take no
    /// containers, so its answer is a List.
    // Cost: O(n), n = elements of `result`.
    fn duckmapped_array(
        &mut self,
        source: &Value,
        result: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if crate::vm::vm_shaped_bounds::is_native_array(source) {
            return Ok(Value::array(result));
        }
        let shape = crate::value::shaped_array::shaped_array_shape(source)
            .filter(|shape| shape[..] == [result.len()]);
        let mut data = crate::value::ArrayData::new(result);
        if let Some(info) = self.types.container_type_metadata(source)
            && self.elements_fit(&info.value_type, &data)?
        {
            data.value_type = Some(info.value_type);
            data.declared_type = info.declared_type;
        }
        let Some(shape) = shape else {
            return Ok(Value::array_with_kind(
                crate::gc::Gc::new(data),
                crate::value::ArrayKind::Array,
            ));
        };
        let array =
            Value::array_with_kind(crate::gc::Gc::new(data), crate::value::ArrayKind::Shaped);
        crate::value::shaped_array::mark_shaped_array(&array, Some(&shape));
        Ok(array)
    }

    /// Whether an array of the element type `of` can hold every one of
    /// `items`; no for an array without one.
    // Cost: O(n) type checks, n = items.
    fn elements_fit(&mut self, of: &str, items: &[Value]) -> Result<bool, RuntimeError> {
        if of.is_empty() {
            return Ok(false);
        }
        for item in items {
            let item = item.deref_container();
            if !item.isa_check(of) && !self.declared_type_accepts(of, &item)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// Recursively apply a block to every leaf element, preserving structure.
    /// Cost: O(t), t = nodes of the structure (one block call per leaf, one
    /// rebuild per aggregate).
    pub(crate) fn deepmap_iterate(
        &mut self,
        block: &Value,
        target: &Value,
    ) -> Result<Value, RuntimeError> {
        self.check_single_parameter(".deepmap", block)?;
        if let Some(mapped) = self.map_quanthash_weights(block, target, WeightMap::Deep) {
            return mapped;
        }
        if let Some(list) = slip_as_list(target) {
            return self
                .deepmap_iterate_inner(block, &list, false)
                .map(list_as_slip);
        }
        let list = capture_list(target);
        let target = list.as_ref().unwrap_or(target);
        self.reify_nested_map_grep_for_read(target)?;
        // A `Buf`/`Blob` is mapped over its elements and rebuilt with its own
        // type (rakudo: `Buf.new(1,2).deepmap(*+1)` is `Buf.new(2,3)`, #21538).
        if let Some((class, elems)) = crate::value::value_buf::buf_hyper_operand(target) {
            let mapped = self.deepmap_iterate_inner(block, &Value::seq(elems), false)?;
            let items = crate::runtime::value_to_list(&mapped);
            return Ok(crate::value::value_buf::buf_hyper_result(class, items));
        }
        self.deepmap_iterate_inner(block, target, false)
    }

    /// Call the deepmap block on a leaf, which lives in `slot`: the value it
    /// answers.
    // Cost: O(1) beyond the call.
    fn deepmap_leaf_call(
        &mut self,
        block: &Value,
        leaf: &Value,
        slot: ElementSlot<'_>,
    ) -> Result<Value, RuntimeError> {
        self.call_on_element(block, leaf, slot)
            .map(|v| v.deref_container())
    }

    /// The hash that `deepmap` and its like answer for the hash `src`. A value
    /// that the type of `src` does not take is refused.
    // Cost: O(n), n = entries; a type check for each one of a typed hash.
    fn checked_mapped_hash(
        &mut self,
        src: &Gc<HashData>,
        mut result: ValueMap,
    ) -> Result<Value, RuntimeError> {
        if !is_map(src) {
            vacate_nils(result.values_mut(), src.value_type.as_deref());
        }
        if let Some(of) = src.value_type.as_deref() {
            self.check_mapped_values(of, result.values())?;
        }
        Ok(Value::hash_with_data(mapped_hash(src, result)))
    }

    /// Refuses the first of `values` that a hash of `of` cannot hold, as an
    /// assignment to one of its elements does.
    // Cost: O(n) type checks, n = values; O(1) for an untyped hash.
    pub(crate) fn check_mapped_values<'v>(
        &mut self,
        of: &str,
        values: impl Iterator<Item = &'v Value>,
    ) -> Result<(), RuntimeError> {
        if matches!(of, "" | "Any" | "Mu") {
            return Ok(());
        }
        for value in values {
            let value = value.deref_container();
            if !value.isa_check(of) && !self.declared_type_accepts(of, &value)? {
                return Err(self.typecheck_assignment_failure(of, &value, None));
            }
        }
        Ok(())
    }

    /// Inner recursive helper. `itemize_result` is true for nested calls
    /// so that sublists get wrapped in Scalar containers.
    fn deepmap_iterate_inner(
        &mut self,
        block: &Value,
        target: &Value,
        itemize_result: bool,
    ) -> Result<Value, RuntimeError> {
        crate::guard_native_stack!(self, self.deepmap_iterate_inner(block, target, itemize_result));
        // ADR-0040 slices 1-2: a `Range`/`Seq` stored as a real `Array`/`Hash`
        // element is itemized as `Scalar(inner)`. The leaf-vs-descend decision
        // is about the VALUE, not about whether it sits in a container, so see
        // through the element's own itemization — the *result*'s itemization is
        // decided independently by `itemize_result`. (An itemized `Array`/
        // `Hash` element needs no unwrapping: its itemization is a kind/flag,
        // so it still matches `ValueView::Array`/`ValueView::Hash`.)
        let target = target.descalarize();
        // An `is rw`/`return-rw` accessor can promote an aggregate element to a
        // `ContainerRef`. That cell is still an aggregate for deepmap's
        // leaf-vs-descend decision. Treating it as a leaf passes the cell to
        // `.clone`, which only clones the cell's handle and lets a later write
        // into the mapped copy reach the original aggregate as well.
        if matches!(target.view(), ValueView::ContainerRef(_)) && !deepmap_element_is_leaf(target) {
            let inner = target.deref_container();
            return self.deepmap_iterate_inner(block, &inner, itemize_result);
        }
        if let Some(list) = range_as_list(target) {
            return self.deepmap_iterate_inner(block, &list, itemize_result);
        }
        if let Some(seq) = self.forced_lazy_receiver(target)? {
            return self.deepmap_iterate_inner(block, &seq, itemize_result);
        }
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        match target.view() {
            // A type object is one item, never iterated (`Array.deepmap(&op)`
            // calls `op` on `Array` itself, as Rakudo does).
            ValueView::Package(_) => self.deepmap_leaf_call(block, target, ElementSlot::Value),
            ValueView::Array(items, kind) => {
                // A sublist is itemized (wrapped in a Scalar container) only when
                // its *parent* is a List, not when the parent is a real Array.
                // Compare Rakudo: `(1,[2,3]).deepmap(*+1)` -> `(2, $[3, 4])` but
                // `[1,[2,3]].deepmap(*+1)` -> `[2, [3, 4]]`.
                let child_itemize = !kind.is_real_array();
                let mut result = Vec::new();
                let live = crate::vm::LiveItems::of_node(&items, kind);
                for (idx, item) in (0..).map_while(|i| Some((i, live.get(i)?))) {
                    let item = &item;
                    let mapped = if deepmap_element_is_leaf(item) {
                        // A new Array stores values in fresh slots. A List can
                        // keep the very container the block returned.
                        let slot = ElementSlot::of_item(&live, idx);
                        if kind.is_real_array() {
                            self.deepmap_leaf_call(block, item, slot)
                        } else {
                            self.call_on_element(block, item, slot)
                        }
                    } else {
                        self.deepmap_iterate_inner(block, item, child_itemize)
                    };
                    match mapped {
                        Ok(v) => push_duckmapped(&mut result, v),
                        Err(e) if e.is_own_next() => continue,
                        // `last` ends this level's iteration (a nested list ends only
                        // itself), keeping what was mapped so far.
                        Err(e) if e.is_own_last() => break,
                        Err(e) => return Err(e),
                    }
                }
                let mut use_real_array = kind.is_real_array()
                    && !crate::value::shaped_array::is_shaped_array(target);
                // If the source array has a type constraint (e.g. `my Str @a`)
                // and the mapped values don't conform, downgrade to a List;
                // if they do, the result keeps the source's parameterization
                // (rakudo#5778: `Str @a` deepmaps to an `Array[Str]`).
                let mut type_info = None;
                let info = use_real_array
                    .then(|| self.types.container_type_metadata(target))
                    .flatten();
                if kind.is_real_array() {
                    let of = info.as_ref().map(|info| info.value_type.as_str()).filter(|of| {
                        !crate::runtime::native_types::is_native_array_element_type(of)
                    });
                    vacate_nils(result.iter_mut(), of);
                }
                if let Some(info) = info {
                    let vt = &info.value_type;
                    // A native array keeps its type when that holds every result.
                    if crate::runtime::native_types::is_native_array_element_type(vt) {
                        let native = super::native_elements::as_native_elements(vt, &result);
                        use_real_array = native.is_some();
                        result = native.unwrap_or(result);
                        type_info = use_real_array.then_some(info);
                    } else if !vt.is_empty() && !self.elements_fit(vt, &result)? {
                        use_real_array = false;
                    } else {
                        type_info = Some(info);
                    }
                }
                let arr_kind = if use_real_array {
                    if itemize_result {
                        crate::value::ArrayKind::ItemArray
                    } else {
                        crate::value::ArrayKind::Array
                    }
                } else if itemize_result {
                    crate::value::ArrayKind::ItemList
                } else {
                    crate::value::ArrayKind::List
                };
                let mut data = crate::value::ArrayData::new(result);
                if let Some(info) = type_info {
                    data.value_type = Some(info.value_type).filter(|vt| !vt.is_empty());
                    data.declared_type = info.declared_type;
                }
                Ok(Value::array_with_kind(crate::gc::Gc::new(data), arr_kind))
            }
            ValueView::Seq(items) => {
                let mut result = Vec::new();
                for item in items.iter() {
                    // Like a List, a Seq maps to a List of the block's results.
                    let mapped = if deepmap_element_is_leaf(item) {
                        self.call_on_element(block, item, ElementSlot::Value)
                    } else {
                        self.deepmap_iterate_inner(block, item, true)
                    };
                    match mapped {
                        Ok(v) => push_duckmapped(&mut result, v),
                        Err(e) if e.is_own_next() => continue,
                        // `last` ends this level's iteration (a nested list ends only
                        // itself), keeping what was mapped so far.
                        Err(e) if e.is_own_last() => break,
                        Err(e) => return Err(e),
                    }
                }
                let kind = if itemize_result {
                    crate::value::ArrayKind::ItemList
                } else {
                    crate::value::ArrayKind::List
                };
                Ok(Value::array_with_kind(crate::gc::Gc::new(crate::value::ArrayData::new(result)), kind))
            }
            ValueView::Hash(map) => {
                let mut result = ValueMap::default();
                for (k, v) in &hash_entries(&map) {
                    let is_leaf = deepmap_element_is_leaf(v);
                    if is_leaf {
                        match self.deepmap_leaf_call(block, v, ElementSlot::of_key(&map, k)) {
                            Ok(val) => {
                                if let ValueView::Slip(items) = val.view()
                                    && items.is_empty()
                                {
                                    continue;
                                }
                                // A real Hash element store (see `duckmap`'s Hash arm).
                                result.insert(k.clone(), mapped_hash_value(&map, val));
                            }
                            Err(e) if e.is_own_next() => continue,
                            Err(e) => return Err(e),
                        }
                        continue;
                    }
                    match self.deepmap_iterate_inner(block, v, true) {
                        Ok(val) => {
                            // Empty slip means the block returned Empty;
                            // drop the key from the result hash.
                            if let ValueView::Slip(items) = val.view()
                                && items.is_empty()
                            {
                                continue;
                            }
                            result.insert(k.clone(), mapped_hash_value(&map, val));
                        }
                        Err(e) if e.is_own_next() => continue,
                        Err(e) => return Err(e),
                    }
                }
                let hash = self.checked_mapped_hash(&map, result)?;
                // A descended-into Hash is itemized in its parent exactly like a
                // descended-into sublist (the `Array`/`Seq` arms above already
                // honour `itemize_result`; this arm silently dropped it).
                // Rakudo: `%(:x({:a(1)})).deepmap({$_})` is `{:x(${:a(1)})}`, and
                // `(1, {:a(2)}).deepmap({$_})` is `(1, ${:a(2)})`. Without the
                // itemization the mapped copy's nested hashes are bare values, so
                // nothing can be BOUND to one — which is how Crane's
                // `Crane::At.at($root, @path){$step}:delete` (on a
                // `container.deepmap({ .clone })` copy) deleted from a temporary
                // instead of from `$root`.
                //
                // `.item()` — NOT `Value::scalar(...)`: a hash's itemization is a
                // per-holder flag on the same `HashData` `Gc`, so `.item()` keeps
                // the store shared, while a `Scalar` wrapper would hand back a
                // copy nothing can mutate in place.
                if itemize_result {
                    Ok(hash.item())
                } else {
                    Ok(hash)
                }
            }
            // Leaf value: apply the block (through a transient container so
            // mutating callables write through to a bare top-level leaf too).
            _ => self.deepmap_leaf_call(block, target, ElementSlot::Value),
        }
    }

    /// `nodemap` — apply a block to each element without descending into sublists.
    pub(crate) fn nodemap_iterate(
        &mut self,
        block: &Value,
        target: &Value,
    ) -> Result<Value, RuntimeError> {
        if Self::is_lazy_for_coerce(target) {
            return Err(RuntimeError::cannot_lazy_action("nodemap"));
        }
        if let Some(list) = range_as_list(target) {
            return self.nodemap_iterate(block, &list);
        }
        // A `Buf`/`Blob` is a list of its elements here, not one item (rakudo
        // answers a `List`: `Buf.new(1,2).nodemap(*+1)` is `(2, 3)`, #21538).
        if let Some((_, elems)) = crate::value::value_buf::buf_hyper_operand(target) {
            return self.nodemap_iterate(
                block,
                &Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(elems)),
                    crate::value::ArrayKind::List,
                ),
            );
        }
        if let Some(seq) = self.forced_lazy_receiver(target)? {
            return self.nodemap_iterate(block, &seq);
        }
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        match target.view() {
            // nodemap always returns a List, even from a real Array or a Seq.
            // Compare Rakudo: `[2,3].nodemap(*+1).WHAT` is `List`.
            ValueView::Array(items, kind) => {
                let mut result = Vec::new();
                let live = crate::vm::LiveItems::of_node(&items, kind);
                for (i, item) in (0..).map_while(|i| Some((i, live.get(i)?))) {
                    let slot = ElementSlot::of_item(&live, i);
                    match self.call_on_element(block, &item, slot) {
                        Ok(v) => result.push(v),
                        Err(e) if e.is_own_next() => continue,
                        // `last` ends this level's iteration (a nested list ends only
                        // itself), keeping what was mapped so far.
                        Err(e) if e.is_own_last() => break,
                        Err(e) => return Err(e),
                    }
                }
                Ok(Value::array(result))
            }
            ValueView::Seq(items) => {
                let mut result = Vec::new();
                for item in items.iter() {
                    match self.call_on_element(block, item, ElementSlot::Value) {
                        Ok(v) => result.push(v),
                        Err(e) if e.is_own_next() => continue,
                        // `last` ends this level's iteration (a nested list ends only
                        // itself), keeping what was mapped so far.
                        Err(e) if e.is_own_last() => break,
                        Err(e) => return Err(e),
                    }
                }
                Ok(Value::array(result))
            }
            // On an Associative, nodemap acts on the values, keeping the keys
            // (raku: "it will act on the values"), and returns a Hash.
            ValueView::Hash(map) => {
                let mut result = ValueMap::default();
                for (k, v) in &hash_entries(&map) {
                    match self.call_on_element(block, v, ElementSlot::of_key(&map, k)) {
                        Ok(mapped) => {
                            // A real Hash element store (see `duckmap`'s Hash arm).
                            let mapped = mapped.deref_container();
                            result.insert(k.clone(), mapped_hash_value(&map, mapped));
                        }
                        Err(e) if e.is_own_next() => continue,
                        Err(e) => return Err(e),
                    }
                }
                self.checked_mapped_hash(&map, result)
            }
            // A single value is a one-element list for nodemap (rakudo:
            // `5.nodemap(*+1)` is `(6,)`), also for a RakuAST node.
            _ => match self.call_on_element(block, target, ElementSlot::Value) {
                Ok(v) => Ok(Value::array(vec![v])),
                Err(e) if e.is_own_next() => Ok(Value::array(Vec::new())),
                Err(e) => Err(e),
            },
        }
    }

    /// Apply duckmap to a single element: try the block, on failure descend.
    /// `itemize` is true when this element sits in a List/Seq/Hash parent —
    /// rakudo itemizes what a descend returns there (`(1, (2, 3)).duckmap(->
    /// Int $x { $x * 10 })` is `(10, $(20, 30))`), so the sublist is one
    /// element of the result rather than something that can flatten. A real
    /// Array parent does not itemize (same rule as deepmap).
    fn duckmap_element(
        &mut self,
        block: &Value,
        value: &Value,
        itemize: bool,
        slot: ElementSlot<'_>,
    ) -> Result<Value, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        let list_kind = |itemize: bool| {
            if itemize {
                crate::value::ArrayKind::ItemList
            } else {
                crate::value::ArrayKind::List
            }
        };
        let with_kind = |result: Vec<Value>, kind: crate::value::ArrayKind| {
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(result)),
                kind,
            )
        };
        // Try to call the block with this value
        match self.call_on_element(block, value, slot) {
            Ok(result) => Ok(result.deref_container()),
            Err(e) if e.is_next() || e.is_last() || e.is_redo() => {
                // Propagate loop control signals (next, last, redo)
                Err(e)
            }
            Err(_) => {
                // Block rejected the value (type mismatch, etc.)
                // Try to descend into iterable structures
                if let Some(list) = range_as_list(value) {
                    let mut result = Vec::new();
                    for item in list.as_list_items().unwrap_or_default() {
                        push_duckmapped(&mut result, self.duckmap_element(block, item, true, ElementSlot::Value)?);
                    }
                    return Ok(with_kind(result, list_kind(itemize)));
                }
                // The item may be the element's container.
                match value.deref_container().view() {
                    ValueView::Array(items, kind) => {
                        let child_itemize = !kind.is_real_array();
                        let mut result = Vec::new();
                        let live = crate::vm::LiveItems::of_node(&items, kind);
                        for (i, item) in (0..).map_while(|i| Some((i, live.get(i)?))) {
                            let slot = ElementSlot::of_item(&live, i);
                            let mapped = self.duckmap_element(block, &item, child_itemize, slot)?;
                            push_duckmapped(&mut result, mapped);
                        }
                        let arr_kind = if kind.is_real_array() {
                            if itemize {
                                crate::value::ArrayKind::ItemArray
                            } else {
                                crate::value::ArrayKind::Array
                            }
                        } else {
                            list_kind(itemize)
                        };
                        Ok(with_kind(result, arr_kind))
                    }
                    ValueView::Seq(items) => {
                        let mut result = Vec::new();
                        for item in items.iter() {
                            push_duckmapped(&mut result, self.duckmap_element(block, item, true, ElementSlot::Value)?);
                        }
                        // A Seq descend comes back as a List (rakudo itemizes
                        // it into an itemized *List*, not a Seq).
                        Ok(with_kind(result, list_kind(itemize)))
                    }
                    ValueView::Hash(map) => {
                        if is_map(&map) {
                            return Err(super::quanthash_map::immutable_result_error("Map"));
                        }
                        let mut result = ValueMap::default();
                        for (k, v) in &hash_entries(&map) {
                            result.insert(k.clone(), self.duckmap_element(block, v, true, ElementSlot::of_key(&map, k))?);
                        }
                        let hash = self.checked_mapped_hash(&map, result)?;
                        if itemize {
                            Ok(Value::scalar(hash))
                        } else {
                            Ok(hash)
                        }
                    }
                    // Not iterable — return unchanged
                    _ => Ok(value.clone()),
                }
            }
        }
    }
}

/// `deepmap`/`duckmap` on a receiver that is not an aggregate answer a
/// one-item list (Rakudo's `Any.deepmap` is `self.list.deepmap`):
/// `42.deepmap(* + 1)` is `(43)`, and a Slip the block answered is flattened.
// Cost: O(k), k = elements of a Slip; else O(1).
pub(crate) fn single_item_as_list(target: &Value, mapped: Value) -> Value {
    let target = target.descalarize();
    let aggregate = matches!(
        target.view(),
        ValueView::Array(..)
            | ValueView::Seq(..)
            | ValueView::Slip(..)
            | ValueView::Hash(..)
            | ValueView::LazyList(..)
            | ValueView::Package(..)
    ) || range_as_list(target).is_some()
        // The weights of a `Bag` are mapped into a `Bag`.
        || quanthash_hyper_kind(target).is_some()
        // A `Buf`/`Blob` is mapped over its elements (#21538).
        || matches!(target.view(), ValueView::Instance { class_name, .. }
            if crate::value::buf_class_names::is_buf_or_blob_class(class_name.as_str()));
    if aggregate {
        mapped
    } else {
        let mut items = Vec::with_capacity(1);
        push_duckmapped(&mut items, mapped);
        Value::array(items)
    }
}

/// Add one mapped element (`deepmap`, `duckmap`) to a list result: a `Slip` the block returned
/// flattens into the list, as in `map` (`[[0,1],[2,3]].duckmap(|*)` is
/// `[0, 1, 2, 3]`; ENIGMA::Machine counts its plugboard ends this way).
// Cost: O(k), k = elements of a returned Slip; O(1) otherwise.
fn push_duckmapped(result: &mut Vec<Value>, v: Value) {
    if let ValueView::Slip(items) = v.view() {
        result.extend(items.iter().cloned());
    } else {
        result.push(v);
    }
}

/// The entries of `map` as they are now, for a loop whose block may store into
/// or assign the very hash it runs over.
// Cost: O(n), n = entries.
fn hash_entries(map: &crate::value::HashData) -> Vec<(String, Value)> {
    map.iter().map(|(k, v)| (k.clone(), v.clone())).collect()
}
