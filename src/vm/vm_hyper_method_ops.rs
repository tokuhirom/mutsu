use super::vm_call_method_ops::MethodName;
use super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;

/// Rebuild a Hash after a hyper operation without dropping its object-hash or
/// typed-container metadata. The stored map keys may be `.WHICH` strings, so
/// losing `original_keys` exposes implementation keys such as `Str|1` to Raku
/// code instead of the original logical keys.
fn hash_with_replaced_map(source: &Value, map: ValueMap) -> Option<Value> {
    let ValueView::Hash(source_data) = source.view() else {
        return None;
    };
    let mut data = crate::value::HashData::new(map);
    data.value_type = source_data.value_type.clone();
    data.key_type = source_data.key_type.clone();
    data.declared_type = source_data.declared_type.clone();
    data.original_keys = source_data.original_keys.clone();
    data.default = source_data.default.clone();
    data.descriptor_name = source_data.descriptor_name.clone();
    data.bare_values = source_data.bare_values;
    Some(Value::hash_with_data(crate::gc::Gc::new(data)))
}

/// The elements a hyper walks over.
///
/// This is deliberately **not** `value_to_list`, which answers a different
/// question: how many elements a value contributes to a flattening list
/// assignment. There an itemized list is one element, and rightly so — `my @x =
/// $(1, 2)` has one. But itemization is a property of the *container* the value
/// sits in, not of the list `>>` is walking, so Rakudo hypers straight into it:
/// `$(:a(1), :b(2))>>.key` is `("a", "b")`, where reading it as a single element
/// gave the one-element `($("a", "b"),)` and every downstream operation then saw
/// one thing (`.sort` on it is a no-op — how `DBIish`'s `$installed>>.key.sort`
/// came out unsorted).
///
/// Nested itemization is untouched: the *elements* keep theirs, because
/// [`itemize_if_descended`] restores it per element.
fn hyper_source_items(target: &Value) -> Vec<Value> {
    match target.view() {
        ValueView::Array(items, kind) if kind.is_itemized() => items.to_vec(),
        _ => crate::runtime::value_to_list(target),
    }
}

/// Which QuantHash a hyper is walking, and how its result is rebuilt.
///
/// A hyper over a Bag/Mix/Set works exactly like a hyper over a Hash: the
/// method is applied to each *weight*, and the result is a QuantHash of the
/// same type built from the **original elements** paired with the mapped
/// weights. `<a a b>.Bag>>.uc` is still `a => 2, b => 1` — `.uc` never sees the
/// elements, only the counts (`2.uc` is `"2"`, which coerces back to `2`).
///
/// The per-type coercion mirrors Rakudo's `deepmap` candidates
/// (`Baggy`/`Mixy`/`MixHash`/`Set`/`SetHash`): a Bag count truncates to `Int`
/// and the element is dropped at `<= 0`; an immutable `Mix` truncates to `Int`
/// too (keeping negatives, dropping `0`) while a `MixHash` keeps the full
/// `Real` weight; a Set feeds the mapper `1` and keeps the element when the
/// result is truthy.
#[derive(Clone, Copy)]
enum QuantHashHyper {
    Bag { mutable: bool },
    Mix { mutable: bool },
    Set { mutable: bool },
}

fn quanthash_hyper_kind(target: &Value) -> Option<QuantHashHyper> {
    match target.view() {
        ValueView::Bag(_, mutable) => Some(QuantHashHyper::Bag { mutable }),
        ValueView::Mix(_, mutable) => Some(QuantHashHyper::Mix { mutable }),
        ValueView::Set(_, mutable) => Some(QuantHashHyper::Set { mutable }),
        _ => None,
    }
}

/// Split a QuantHash's `elem => weight` pair list (as produced by
/// [`hyper_source_items`]) into the parallel element and weight lists. The
/// weights become the hyper's items, so the method is applied to them; the
/// elements are kept aside to rebuild the result.
fn split_quanthash_items(kind: QuantHashHyper, items: &[Value]) -> (Vec<Value>, Vec<Value>) {
    let mut elems = Vec::with_capacity(items.len());
    let mut weights = Vec::with_capacity(items.len());
    for item in items {
        let (elem, weight) = match item.view() {
            ValueView::Pair(k, v) => (Value::str(k.to_string()), v.clone()),
            ValueView::ValuePair(k, v) => ((*k).clone(), (*v).clone()),
            // A bare element (no weight recorded): a Set entry, whose weight is 1.
            _ => (item.clone(), Value::int(1)),
        };
        elems.push(elem);
        // Rakudo's Set/SetHash `deepmap` calls the mapper with the Int `1`, not
        // with the `True` that `.values` reports.
        weights.push(match kind {
            QuantHashHyper::Set { .. } => Value::int(1),
            _ => weight,
        });
    }
    (elems, weights)
}

/// `.Int` on a mapped weight, the way Rakudo's Baggy/Mixy `deepmap` coerces it:
/// truncating towards zero. This is deliberately not plain
/// [`crate::runtime::utils::to_int`], which parses a string as an integer and so
/// reads the `"1.5"` that `(a => 1.5).Mix>>.Str` produces as `0` — dropping the
/// element instead of weighting it `1`.
fn hyper_weight_as_int(v: &Value) -> i64 {
    match crate::runtime::utils::to_float_value(v) {
        Some(f) => f.trunc() as i64,
        // Not a number at all (a list, an instance, ...): fall back to the
        // general coercion, which counts elements the way `.Int` on a Cool does.
        None => crate::runtime::utils::to_int(v),
    }
}

/// Rebuild the QuantHash result of a hyper from the original elements and the
/// per-weight method results. See [`QuantHashHyper`] for the coercion rules.
fn rebuild_quanthash_hyper(kind: QuantHashHyper, elems: &[Value], results: &[Value]) -> Value {
    let mut originals = ValueMap::default();
    match kind {
        QuantHashHyper::Bag { mutable } => {
            let mut counts = std::collections::HashMap::new();
            for (elem, result) in elems.iter().zip(results) {
                let count = hyper_weight_as_int(result);
                if count <= 0 {
                    continue;
                }
                let (key, elem) = crate::runtime::utils::quanthash_elem_entry(elem);
                crate::runtime::utils::record_quanthash_original(&mut originals, &key, &elem);
                *counts.entry(key).or_insert(0) += count;
            }
            if mutable {
                Value::bag_hash_typed(counts, originals)
            } else {
                Value::bag_typed(counts, originals)
            }
        }
        QuantHashHyper::Mix { mutable } => {
            let mut weights = std::collections::HashMap::new();
            for (elem, result) in elems.iter().zip(results) {
                // An immutable Mix truncates the mapped weight to Int; a
                // MixHash keeps it Real. Either way a zero weight drops the
                // element (a negative one does not).
                let weight = if mutable {
                    crate::runtime::utils::to_float_value(result).unwrap_or(0.0)
                } else {
                    hyper_weight_as_int(result) as f64
                };
                if weight == 0.0 {
                    continue;
                }
                let (key, elem) = crate::runtime::utils::quanthash_elem_entry(elem);
                crate::runtime::utils::record_quanthash_original(&mut originals, &key, &elem);
                *weights.entry(key).or_insert(0.0) += weight;
            }
            if mutable {
                Value::mix_hash_with_original_keys(weights, originals)
            } else {
                Value::mix_with_original_keys(weights, originals)
            }
        }
        QuantHashHyper::Set { mutable } => {
            let mut set = std::collections::HashSet::new();
            for (elem, result) in elems.iter().zip(results) {
                if result.truthy() {
                    crate::runtime::utils::quanthash_insert_set(&mut set, &mut originals, elem);
                }
            }
            if mutable {
                Value::set_hash_typed(set, originals)
            } else {
                Value::set_typed(set, originals)
            }
        }
    }
}

/// Whether a hyper subscript index is a *slice* (a Range or multi-element list),
/// as opposed to a single scalar key/position. Shared with ordinary subscript
/// dispatch; an itemized list remains a single key.
pub(super) fn hyper_subscript_index_is_slice(v: &Value) -> bool {
    match v.view() {
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. }
        | ValueView::Seq(..)
        | ValueView::Slip(..) => true,
        // A bare list `{1,2}` is a slice; an *itemized* list or array — `$(1,2)`,
        // or the `['b']` a `$`-variable holds — is a single key (matching
        // `exec_index_op_with_positional`'s itemization rule).
        ValueView::Array(_, kind) => !kind.is_itemized(),
        _ => false,
    }
}

/// Extracts the callable name from a "method value" used as a dynamic hyper
/// target (`».$var`, `>>.&$var`), if `v` is one of the shapes that IS a
/// callable rather than a plain method-name string. ADR-0019 Phase F box F1
/// made `.^lookup`/`.^find_method` return a Method/Submethod `Instance`
/// instead of a `Sub`/`Routine` (`todo/tickets/classhow-lookup-returns-sub-
/// not-method-instance.md`), so this must recognize that shape too — reading
/// its `__mutsu_lookup_method` attribute (falling back to the display `name`
/// attribute, stripping the `!` private-method prefix) the same way `.wrap`
/// already does. `None` means "not callable, stringify as a method name" (the
/// pre-existing path for a plain `Str`/`Symbol` method-name value).
fn method_value_callable_name(v: &Value) -> Option<String> {
    match v.view() {
        ValueView::Sub(data) => Some(data.name.resolve()),
        ValueView::WeakSub(weak) => weak.upgrade().map(|d| d.name.resolve()),
        ValueView::Routine { name, .. } => Some(name.resolve()),
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::sym_in!(class_name, "Method" | "Submethod" | "Regex") => {
            let am = attributes.as_map();
            am.get("__mutsu_lookup_method")
                .map(|v| v.to_string_value())
                .or_else(|| {
                    am.get("name")
                        .map(|v| v.to_string_value().trim_start_matches('!').to_string())
                })
        }
        _ => None,
    }
}

/// Whether a method/routine name is *nodal* — natively defined on the list type
/// so a hyper applies it at the node level instead of descending to the leaves.
/// Raku marks these routines `is nodal`; this is mutsu's approximation of that
/// set, shared by the method-hyper path and the `>>.&nodal-builtin` path.
///
/// Nodality decides two things at once: whether `>>` descends into an Iterable
/// element, and (in `exec_hyper_method_call_op`'s `result_kind`) whether the
/// result is a `List` rather than an `Array`. So a name wrongly listed here is
/// doubly wrong — `my @a = (1,2),(3,); @a>>.Str` must descend and give
/// `[("1", "2"), ("3",)]`, not stringify each node into `("1 2", "3")`.
///
/// **Coercers and introspectors are NOT nodal** (`.Str`, `.gist`, `.raku`,
/// `.Int`, `.Bool`, `.defined`, …): Rakudo marks only the genuinely
/// list-shaped routines `is nodal`. They used to be listed here, which is why
/// `@a>>.Str` returned a `List` where raku returns an `Array`.
///
/// Rakudo decides it by the method the receiver's own type finds
/// (`@a.can($name)[0].?nodal`). Every method that is nodal on `Array`,
/// `List`, `Seq`, `Hash` and `Range` alike in rakudo 2026.11 is listed
/// (`invert` was missing, so `@pairs».invert` was an `Array`, #21272);
/// `eager` is not, as it is nodal only on `Seq`, `Hash` and `Range`.
///
/// The metaobject introspectors (`.WHAT`/`.WHO`/`.HOW`/`.DEFINITE`/`.WHERE`)
/// are not nodal either: rakudo 2026.11 hypers them per element like any
/// method (`(1,2)».WHAT` is `((Int) (Int))`, #21487).
fn is_nodal_list_method(name: &str) -> bool {
    matches!(
        name,
        "join"
            | "elems"
            | "end"
            | "sort"
            | "reverse"
            | "unique"
            | "squish"
            | "pick"
            | "roll"
            | "head"
            | "tail"
            | "first"
            | "min"
            | "max"
            | "minmax"
            | "sum"
            | "flat"
            | "List"
            | "Array"
            | "Seq"
            | "Slip"
            | "Supply"
            | "Set"
            | "SetHash"
            | "Bag"
            | "BagHash"
            | "Mix"
            | "MixHash"
            | "hash"
            | "Hash"
            | "kv"
            | "keys"
            | "values"
            | "tree"
            | "pairs"
            | "antipairs"
            | "invert"
            | "serial"
            | "slice"
            | "classify"
            | "categorize"
            | "map"
            | "grep"
            | "reduce"
            | "produce"
            | "combinations"
            | "permutations"
            | "rotate"
            | "batch"
            | "rotor"
            | "repeated"
            | "snip"
            | "list"
            | "AT-POS"
            | "AT-KEY"
            | "postcircumfix:<[ ]>"
            | "postcircumfix:<{ }>"
            | "EXISTS-POS"
            | "EXISTS-KEY"
            | "DELETE-POS"
            | "DELETE-KEY"
            | "ASSIGN-POS"
            | "ASSIGN-KEY"
            | "BIND-POS"
            | "BIND-KEY"
            | "push"
            | "pop"
            | "shift"
            | "unshift"
            | "append"
            | "prepend"
            | "splice"
            | "all"
            | "any"
            | "one"
            | "none"
            | "duckmap"
            | "deepmap"
            | "nodemap"
            | "flatmap"
            | "pairup"
    )
}

/// Push one element's hyper result, flattening a `Slip` into the result list.
///
/// A hyper is built on `deepmap`, so a method that returns a `Slip` (`slip(...)`
/// or `make @x.Slip`) contributes its *elements* to the result, exactly as it
/// would from `map` — `@objs>>.made` over methods returning `slip('a', %h)` is
/// `["a", %h, ...]`, not `[slip("a", %h), ...]`. Keeping the Slip nested also
/// corrupted the values downstream: `.flat` then descended into it and
/// decomposed a contained Hash into its Pairs (Template::Mustache's parse tree).
/// An empty Slip contributes nothing, which is what `Empty` means.
fn push_hyper_result(results: &mut Vec<Value>, result: Value) {
    if let ValueView::Slip(elems) = result.view() {
        results.extend(elems.iter().cloned());
    } else {
        results.push(result);
    }
}

/// Itemize the hyper result of an element the hyper *descended into*.
///
/// Rakudo's `deepmap` (which non-nodal `>>.foo` is built on) recurses into an
/// element that is `Iterable` and itemizes what comes back, but applies the
/// method directly to a leaf and leaves that result alone. So `((1,),)>>.succ`
/// is `($(2,),)` while `(1,2)>>.Array` stays `([1], [2])` — the deciding factor
/// is the *source* element's shape, not the result's.
fn itemize_if_descended(source: &Value, result: Value) -> Value {
    if !matches!(
        source.view(),
        ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_) | ValueView::Hash(_)
    ) {
        return result;
    }
    match result.view() {
        ValueView::Array(items, kind) => Value::array_with_kind(items.clone(), kind.itemize()),
        _ => Value::scalar(result.clone()),
    }
}

impl Interpreter {
    /// Write a mutating hyper's result back to its *named* `@`/`%` target
    /// variable precisely. If the variable is bound (holds a shared
    /// `ContainerRef` cell, e.g. `$b := @a`), write through the cell so all
    /// aliases observe the change; otherwise replace the binding (COW-detach) so
    /// a copy (`my @x = @a`) keeps its own backing and is not corrupted. This is
    /// the lvalue-precise alternative to the Arc-identity binding scan, which
    /// cannot tell a bound alias from a COW copy.
    fn write_back_hyper_target_var(&mut self, code: &CompiledCode, var: &str, new_val: Value) {
        if let Some(ValueView::ContainerRef(cell)) = self.env().get(var).map(Value::view) {
            cell.store(new_val);
            return;
        }
        if let Some(slot) = self.find_local_slot(code, var)
            && let ValueView::ContainerRef(cell) = self.locals[slot].view()
        {
            cell.store(new_val);
            return;
        }
        // ADR-0039 slice 2: otherwise write THROUGH the existing container
        // node. The old fallback was `set_env_with_main_alias` plus
        // `locals_set_by_name`, and the latter is a `position` search over
        // `code.locals` — so under a same-named shadow (a file-scope `my @r;`
        // plus a block's own `my @r = (1,2,3)`) it wrote the OUTER slot and
        // `@r»++` answered `1 2 3`. Copying the result into the node the
        // binding already holds reaches every holder — the slot, a by-value
        // capture, a `:=` alias — and needs no slot search at all. That is also
        // why a compiler-baked `HyperMethodCall` target slot is unnecessary
        // here.
        //
        // Restricted to an `@`/`%` target on purpose. A scalar-held QuantHash
        // (`my $b := <a b>.BagHash; $b>>--`) must keep its node: the hyper
        // RETURNS the original QuantHash, and that return value shares the very
        // node an in-place overwrite would rewrite (`t/hyper-postfix-quanthash.t`
        // "returns the original").
        if var.starts_with(['@', '%'])
            && let Some(current) = self.get_env_with_main_alias(var)
            && Self::container_rebuild_in_place(&current.into_deref(), &new_val).is_some()
        {
            return;
        }
        self.set_env_with_main_alias(var, new_val.clone());
        self.locals_set_by_name(code, var, new_val);
    }

    /// `$b>>++` / `$b>>--` on a Bag/Mix/Set: apply the postfix op to each weight,
    /// return the *original* QuantHash, and write the in/decremented weights back
    /// to the source variable. A Bag count that reaches <= 0 (a Mix weight that
    /// reaches 0.0) removes the element; an immutable Bag/Mix/Set has read-only
    /// weights and errors like Raku ("postfix:<--> requires mutable arguments").
    fn exec_hyper_quant_postfix(
        &mut self,
        code: &CompiledCode,
        target: &Value,
        target_var: Option<&str>,
        increment: bool,
    ) -> Result<(), RuntimeError> {
        let is_mutable = matches!(
            target.view(),
            ValueView::Bag(_, true) | ValueView::Mix(_, true) | ValueView::Set(_, true)
        );
        if !is_mutable {
            let opname = if increment {
                "postfix:<++>"
            } else {
                "postfix:<-->"
            };
            return Err(
                // Rakudo names the weights it steps `Int:D` for every
                // QuantHash kind.
                crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                    opname,
                    Some(&Value::int(1)),
                ),
            );
        }
        let delta: i64 = if increment { 1 } else { -1 };
        let new_value = match target.view() {
            ValueView::Bag(bag, _) => {
                let mut counts = std::collections::HashMap::new();
                for (k, c) in bag.counts.iter() {
                    let n = c + num_bigint::BigInt::from(delta);
                    if num_traits::Signed::is_positive(&n) {
                        counts.insert(k.clone(), n);
                    }
                }
                Value::bag_hash_big(counts)
            }
            ValueView::Mix(mix, _) => {
                let mut weights = std::collections::HashMap::new();
                for (k, w) in mix.iter() {
                    let n = crate::builtins::mix_weight::add(
                        w.clone(),
                        crate::value::MixWeight::Int(delta),
                    );
                    if n != 0.0 {
                        weights.insert(k.clone(), n);
                    }
                }
                Value::mix_hash(weights)
            }
            ValueView::Set(set, _) => {
                // Set membership is weight 1: `++` keeps the element (weight 2 is
                // still "present"), `--` drops it (weight 0).
                let mut elems = std::collections::HashSet::new();
                if increment {
                    for k in set.elements.iter() {
                        elems.insert(k.clone());
                    }
                }
                Value::set_hash(elems)
            }
            _ => unreachable!(),
        };
        if let Some(var) = target_var {
            self.write_back_hyper_target_var(code, var, new_value);
        }
        // Postfix returns the original QuantHash unchanged (the source var now
        // holds the mutated copy; `target` still points at the original backing).
        self.stack.push(target.clone());
        Ok(())
    }

    /// Cost: O(e) method calls, e = elements (leaves, for nested input) of the
    /// invocant; results built eagerly.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_hyper_method_call_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        target_name_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        self.exec_hyper_method_call_named_op(
            code,
            MethodName::from_const(code, name_idx, quoted),
            arity,
            modifier_idx,
            target_name_idx,
            arg_sources_idx,
        )
    }

    /// The `HyperMethodCall` body for an already-resolved method name;
    /// `HyperMethodCallDynamic` delegates a run-time method name here and owns
    /// only the Callable form (#9454). Stack: `[.., target, args...]`.
    pub(super) fn exec_hyper_method_call_named_op(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        target_name_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // The compiler asks for the elements' containers where the results are
        // written (`@a»[0]»++`, `list_item_cells.rs`).
        let (method_raw, wants_cells) = match name.raw.strip_prefix("__mutsu_cells:") {
            Some(subscript) => (subscript, true),
            None => (name.raw, false),
        };
        let quoted = name.quoted;
        let target_var: Option<String> = target_name_idx
            .map(|idx| crate::vm::vm_value_helpers::const_str(code, idx).to_string());
        let modifier = modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx));
        let arity = arity as usize;
        if self.stack.len() < arity + 1 {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in HyperMethodCall",
            ));
        }
        let start = self.stack.len() - arity;
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // ADR-0054 S3: spread only the `|EXPR` positions -- this opcode has
        // never tracked rw-arg sources, so the decoded name list is
        // discarded (it exists solely to keep the slip-position decoder
        // in the shared helper).
        let (args, _arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax(
            code,
            raw_args,
            arg_sources_idx,
            None,
        );
        let target = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in HyperMethodCall target")
        })?;
        let (target, target_was_itemized) = hyper_target(target);
        if arity == 0 && !quoted && method_raw == "__mutsu_hyper_zen" {
            let items = hyper_source_items(&target);
            let result = items.into_iter().map(Value::deitemize_element).collect();
            self.stack.push(Value::array(result));
            return Ok(());
        }
        self.consume_hyper_seq_target(&target)?;
        // A not-yet-forced lazy list (`gather { take 1 }`, a finite `.map` pipe,
        // or an explicitly `lazy`-marked but finite list) carries an EMPTY
        // cache, and `hyper_source_items` below is a static reader that cannot
        // run the VM -- so it read zero elements and the whole hyper silently
        // answered `()`. Force it here first. Only a genuinely infinite /
        // unreifiable list (`is_lazy_infinite()`: an infinite sequence spec, an
        // endpoint-less closure sequence, or a pipe over an infinite source) is
        // left unforced, so it cannot hang -- it falls through to
        // `hyper_source_items` and downstream raises `X::Cannot::Lazy`.
        let target = match target.view() {
            ValueView::LazyList(ll) if !ll.is_lazy_infinite() => {
                Value::seq(self.force_lazy_list_vm(&ll)?)
            }
            _ => target,
        };
        // `$b>>++` / `$b>>--` on a Bag/Mix/Set applies the postfix op to each
        // *weight* (treating the QuantHash like a Hash of weights): it returns
        // the *original* QuantHash and writes the in/decremented weights back to
        // the source variable. Handled here because the generic value_to_list path
        // below expands a QuantHash to its elements, not its keyed weights.
        if matches!(method_raw, "postfix:<++>" | "postfix:<-->")
            && matches!(
                target.view(),
                ValueView::Bag(..) | ValueView::Mix(..) | ValueView::Set(..)
            )
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "hypermethodcall",
                "quant-postfix",
            );
            return self.exec_hyper_quant_postfix(
                code,
                &target,
                target_var.as_deref(),
                method_raw == "postfix:<++>",
            );
        }
        // `$buf>>++` steps the elements where they are stored.
        let target = if matches!(method_raw, "postfix:<++>" | "postfix:<-->")
            && let Some(elements) = self.element_reference(&target, &Value::WHATEVER, true)
        {
            elements
        } else {
            target
        };
        // Hyper method/postfix on a Hash applies to each *value*, preserving the
        // keys: `%h>>.uc` and `%h>>!` yield a Hash, not a list of pairs.
        let hash_source = if matches!(target.view(), ValueView::Hash(..)) {
            Some(target.clone())
        } else {
            None
        };
        let hash_keys: Option<Vec<String>> = if let ValueView::Hash(map) = target.view() {
            Some(map.keys().cloned().collect())
        } else {
            None
        };
        // For Buf/Blob instances, expand to individual byte values for hyper dispatch
        let mut items = if let Some(keys) = &hash_keys {
            if let ValueView::Hash(map) = target.view() {
                keys.iter()
                    .map(|k| map.get(k).cloned().unwrap_or(Value::NIL))
                    .collect()
            } else {
                Vec::new()
            }
        } else if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
            && crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
        {
            crate::value::value_buf::buf_elems_or_empty(&attributes)
        } else if crate::value::value_buf::buf_target(&target).is_some() {
            // A buffer-backed positional (upstream NativeCall's `CArray[T]`, an
            // instance of its composed class or a mixin over a `CArray`) is
            // `Positional`: hyper over the elements
            // its `.list` reads, not over the CArray as one item.
            // Cost: O(n) to materialize the elements, n = elements.
            let list = self.try_compiled_method_or_interpret(target.clone(), "list", vec![])?;
            hyper_source_items(&list)
        } else if let Some(elems) = if matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..)
        ) {
            // A user class that composes `Iterable` is walked through its
            // `iterator` (rakudo's `deepmap` reads `self.iterator`):
            // `$seqy>>.id` calls `.id` on each element, not on the object.
            // Cost: O(n) iterator pulls, n = elements.
            self.try_iterable_instance_items(&target)?
        } else {
            None
        } {
            elems
        } else {
            hyper_source_items(&target)
        };
        // A missing element of a slice gets its Array first.
        if crate::builtins::method_table::appends_elements(method_raw) {
            for item in items.iter_mut() {
                if item.is_hash_entry_ref_value() {
                    *item = self.vivify_element_array(item.clone())?;
                }
            }
        }
        // A QuantHash target hypers over its *weights*, keeping the elements
        // aside to rebuild the same QuantHash type below (see `QuantHashHyper`).
        let quant_kind = quanthash_hyper_kind(&target);
        let quant_elems = quant_kind.map(|kind| {
            let (elems, weights) = split_quanthash_items(kind, &items);
            items = weights;
            elems
        });
        let mut results = Vec::with_capacity(items.len());
        // A "nodal" hyper method (one natively defined on the list type, e.g.
        // .reverse/.sort/.elems) operates on each node rather than recursing to
        // leaves, and its hyper result is a List rather than an Array.
        let mut method_is_nodal = false;
        // A per-element native method may raise a *resumable* warn (e.g.
        // `.indent(-N)` when asked to outdent more than exists). We cannot
        // suspend the Rust loop to let an enclosing `CONTROL { .resume }` resume
        // mid-iteration, so for the plain Array/List result path we collect the
        // first such warn, use each element's carried resume value, and re-raise
        // once after the loop with the *whole* result as the resume value. That
        // lets the outer CONTROL (or the default warn handler) resume the entire
        // hyper expression instead of aborting it. Container targets
        // (Hash/Set/Bag/Mix) take their own early-return paths, so we leave their
        // warns propagating as before.
        let collect_warns = hash_keys.is_none() && quant_kind.is_none();
        let mut pending_warn: Option<RuntimeError> = None;
        // One spelling for the whole target: rewrite and intern it once, not
        // per element (#8998).
        let method = crate::vm::vm_call_helpers::rewrite_method_name(method_raw, modifier);
        let method_sym = if method == name.raw {
            name.sym
        } else {
            Symbol::intern(&method)
        };
        // `>>++` / `>>--` steps each element's container (#23155).
        let steps_container = matches!(method.as_str(), "postfix:<++>" | "postfix:<-->");
        let bare_elements = steps_container && hash_keys.is_none() && holds_bare_elements(&target);
        for (idx, item) in items.iter_mut().enumerate() {
            // A missing element (`@a»[2]»++`): the step creates it.
            if steps_container && item.is_hash_entry_ref_value() {
                let old = Self::normalize_incdec_source(item.hash_entry_read());
                let new = if method == "postfix:<++>" {
                    self.increment_value_smart(&old)?
                } else {
                    self.decrement_value_smart(&old)?
                };
                item.hash_entry_write(new);
                results.push(old);
                continue;
            }
            // ADR-0058: an element that is itself a `.map` / `.grep` Seq
            // (`(<a b>, <c>).map({ $_.grep(...) })».join`) has not run its
            // callback; the method sees (and the recursion below walks) the
            // elements, so run it first.
            self.reify_map_grep_seq(item)?;
            // Special case: CALL-ME on callable items (from >>.(args) syntax).
            // Instead of method dispatch, invoke the item directly as a callable.
            // A Junction of callables is called as `$j(args)` is: the call
            // autothreads over it (#20447).
            if method == "CALL-ME"
                && matches!(
                    item.view(),
                    ValueView::Sub(..)
                        | ValueView::WeakSub(..)
                        | ValueView::Routine { .. }
                        | ValueView::Mixin(..)
                        | ValueView::Junction { .. }
                )
            {
                crate::vm::vm_stats::record_dispatch_entry_intercept("hypermethodcall", "call-me");
                let val = self.vm_call_on_value(item.clone(), args.clone(), None)?;
                results.push(val);
                continue;
            }
            // Special case: user-defined postfix:<...> operators applied via hyper (>>op / >>op).
            // These are function calls, not method calls.
            // Exclude built-in postfix operators (++, --) which are handled by method dispatch.
            if method.starts_with("postfix:<")
                && !matches!(method.as_str(), "postfix:<++>" | "postfix:<-->")
            {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "hypermethodcall",
                    "user-postfix-op",
                );
                let mut call_args = vec![item.clone()];
                call_args.extend(args.clone());
                let empty_fns = CompiledFns::default();
                let val = self.call_function_compiled_first(&method, call_args, &empty_fns)?;
                results.push(val);
                continue;
            }
            // Built-in postfix `++`/`--` on a shared `ContainerRef` element (e.g.
            // `@a.grep(...)>>++`, whose matched elements alias @a's slots): mutate
            // the inner value THROUGH the cell so the source array observes it, and
            // return the pre-increment value (postfix semantics). The cell is left
            // in place, so the source aliasing survives. A plain (non-cell) element
            // falls through to the ordinary in-place method dispatch below.
            if matches!(method.as_str(), "postfix:<++>" | "postfix:<-->")
                && let ValueView::ContainerRef(cell) = item.view()
            {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "hypermethodcall",
                    "containerref-postfix",
                );
                let inner = cell.load();
                let new_val = if method == "postfix:<++>" {
                    self.increment_value_smart(&inner)?
                } else {
                    self.decrement_value_smart(&inner)?
                };
                cell.lock().unwrap().clone_from(&new_val);
                results.push(inner);
                continue;
            }
            // The same for an element of a `Buf`, whose container is a Proxy.
            if steps_container && item.is_proxy_value() {
                let old = self.auto_fetch_proxy(item)?;
                let new_val = if method == "postfix:<++>" {
                    self.increment_value_smart(&old)?
                } else {
                    self.decrement_value_smart(&old)?
                };
                self.assign_proxy_lvalue(item.clone(), new_val)?;
                results.push(old);
                continue;
            }
            // A shared `ContainerRef` element (a `.grep` rw alias / `:=`-bound
            // slot) flowing through a hyper method call (`@a.grep(...)>>.made`):
            // dispatch on the inner value, then write any in-place mutation back
            // THROUGH the cell so the source array observes it and the result
            // array keeps its source aliasing.
            // Tag-probed: this runs per element, and a `view()` would
            // materialize a lazy Match just to see it is not a cell.
            let hyper_cell = if item.is_container_ref()
                && let ValueView::ContainerRef(cell) = item.view()
            {
                let cell = cell.clone();
                *item = cell.load();
                Some(cell)
            } else {
                None
            };
            // A user method of the element's class shadows the native one. A
            // hyper call is ordinary dispatch, also for a MOP macro's name
            // (`(C.new,)».WHAT` calls a user `method WHAT`, ADR-22082 D4).
            let mut skip_native = method == "VAR";
            // Nil's FALLBACK must not absorb a method augmented onto one of
            // its ancestors, just as the scalar MethodCall path checks.
            if item.is_nil() && !skip_native {
                skip_native = self.user_shadows_builtin(item, method_sym, &args)?;
            }
            // Set when the element is an object whose class declares the
            // method: see the leaf dispatch below.
            let mut user_method_on_instance = false;
            // Set when the element ran on that dispatch (it cannot rebind it).
            let mut element_untouched = false;
            if !skip_native {
                let class_name = if item.is_lazy_match_value() {
                    // Lazy Match: read the cursor class off the node (a grammar
                    // cursor reports the grammar's own type) — no materialization.
                    Some(item.match_dispatch_class().to_string())
                } else {
                    match item.view() {
                        ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                        ValueView::Package(name) => Some(name.resolve()),
                        _ => None,
                    }
                };
                if let Some(cn) = class_name
                    && self.has_user_method(&cn, &method)
                {
                    skip_native = true;
                    // An element held in a shared cell (an attribute read
                    // `$!l, $!r`, a `.grep` rw alias) is the invocant by value
                    // all the same; the cell is only re-wrapped below.
                    user_method_on_instance = !item.is_lazy_match_value()
                        && matches!(item.view(), ValueView::Instance { .. });
                }
            }
            let item_args = args.clone();
            match modifier {
                Some("?") => {
                    let val = if !skip_native {
                        if let Some(native_result) =
                            self.try_native_method(item, method_sym, &item_args)
                        {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "hypermethodcall",
                                "native",
                            );
                            match native_result {
                                Ok(value) => value,
                                Err(error)
                                    if self
                                        .optional_call_missed_receiver(&error, &method, item) =>
                                {
                                    Value::package(crate::symbol::wk::any())
                                }
                                Err(error) => return Err(error),
                            }
                        } else {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "hypermethodcall",
                                "user",
                            );
                            match self
                                .call_method_mut_with_temp_target(item, &method, item_args, idx)
                            {
                                Ok((v, updated)) => {
                                    *item = updated;
                                    v
                                }
                                Err(error)
                                    if self
                                        .optional_call_missed_receiver(&error, &method, item) =>
                                {
                                    Value::package(crate::symbol::wk::any())
                                }
                                Err(error) => return Err(error),
                            }
                        }
                    } else {
                        crate::vm::vm_stats::record_dispatch_entry_outcome(
                            "hypermethodcall",
                            "user",
                        );
                        match self.call_method_mut_with_temp_target(item, &method, item_args, idx) {
                            Ok((v, updated)) => {
                                *item = updated;
                                v
                            }
                            Err(error)
                                if self.optional_call_missed_receiver(&error, &method, item) =>
                            {
                                Value::package(crate::symbol::wk::any())
                            }
                            Err(error) => return Err(error),
                        }
                    };
                    results.push(val);
                }
                Some("+") => {
                    let vals = if !skip_native {
                        if let Some(native_result) =
                            self.try_native_method(item, method_sym, &item_args)
                        {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "hypermethodcall",
                                "native",
                            );
                            // One result per MRO level defining the method
                            // (builtin-MRO all-candidates; hyper `».+`).
                            let r = native_result?;
                            let count = self.builtin_mro_method_candidate_count(item, &method);
                            vec![r; count]
                        } else {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "hypermethodcall",
                                "user",
                            );
                            let (v, updated) = self
                                .call_method_all_with_temp_target(item, &method, item_args, idx)?;
                            *item = updated;
                            v
                        }
                    } else {
                        crate::vm::vm_stats::record_dispatch_entry_outcome(
                            "hypermethodcall",
                            "user",
                        );
                        let (v, updated) =
                            self.call_method_all_with_temp_target(item, &method, item_args, idx)?;
                        *item = updated;
                        v
                    };
                    // `.+`/`.*` yield a List (parens), not an Array.
                    results.push(Value::array(vals));
                }
                Some("*") => {
                    if !skip_native
                        && let Some(native_result) =
                            self.try_native_method(item, method_sym, &item_args)
                    {
                        crate::vm::vm_stats::record_dispatch_entry_outcome(
                            "hypermethodcall",
                            "native",
                        );
                        match native_result {
                            Ok(v) => {
                                let count = self.builtin_mro_method_candidate_count(item, &method);
                                results.push(Value::array(vec![v; count]))
                            }
                            Err(_) => results.push(Value::array(vec![])),
                        }
                    } else {
                        crate::vm::vm_stats::record_dispatch_entry_outcome(
                            "hypermethodcall",
                            "user",
                        );
                        match self.call_method_all_with_temp_target(item, &method, item_args, idx) {
                            Ok((vals, updated)) => {
                                *item = updated;
                                results.push(Value::array(vals));
                            }
                            Err(_) => results.push(Value::array(vec![])),
                        }
                    }
                }
                // `>>.[1;0]` reads each element as `.[1;0]` does.
                _ if modifier.is_none()
                    && item_args.len() > 1
                    && method == "AT-POS"
                    && !matches!(item.view(), ValueView::Instance { .. }) =>
                {
                    let ndims = item_args.len() as u32;
                    self.stack.push(item.clone());
                    self.stack.extend(item_args);
                    self.exec_multi_dim_index_op(ndims, true)?;
                    results.push(self.stack.pop().unwrap_or(Value::NIL));
                    method_is_nodal = true;
                }
                _ if modifier.is_none()
                    && item_args.len() == 1
                    && matches!(
                        method.as_str(),
                        "postcircumfix:<[ ]>" | "postcircumfix:<{ }>"
                    ) =>
                {
                    // Apply the subscript operator to each element, including
                    // user candidates. Explicit AT-POS/AT-KEY calls stay methods.
                    crate::vm::vm_stats::record_dispatch_entry_intercept(
                        "hypermethodcall",
                        "subscript",
                    );
                    let is_positional = method == "postcircumfix:<[ ]>";
                    self.stack.push(item.clone());
                    self.stack.push(item_args[0].clone());
                    // Over a hash, the results are the values of a new hash.
                    if wants_cells && hash_keys.is_none() {
                        self.exec_index_autovivify_lazy_op_raw_list_elem(
                            true,
                            is_positional,
                            true,
                        )?;
                    } else {
                        self.exec_index_op_with_positional(is_positional)?;
                    }
                    results.push(self.stack.pop().unwrap_or(Value::NIL));
                    // AT-POS/AT-KEY are nodal: the hyper result is a List even
                    // over an Array target (see `result_kind` below).
                    method_is_nodal = true;
                }
                _ => {
                    // Hyper method dispatch on nested list/array/seq items.
                    // Raku's >> descends into Iterable structures, but stops
                    // if the method is natively defined on the list type
                    // (e.g., .join, .elems, .sort, .reverse, .unique, .squish).
                    // (Lazy-Match gate: a `view()` here would materialize a
                    // lazy Match per `».method` element just to see it is not
                    // an Iterable.)
                    let is_iterable_item = !item.is_lazy_match_value()
                        && matches!(
                            item.view(),
                            ValueView::Array(..)
                                | ValueView::Seq(..)
                                | ValueView::Slip(..)
                                | ValueView::Hash(..)
                        );
                    // A qualified dispatch (`».Any::elems`) still names a
                    // plain list-native method once the owner prefix is
                    // stripped, so nodality is decided on the unqualified tail.
                    let unqualified_method = crate::qualified::last_segment(method_sym).as_str();
                    let is_list_native_method = is_nodal_list_method(unqualified_method);
                    if is_list_native_method {
                        method_is_nodal = true;
                    }
                    // A user class composing `Iterable` descends through its
                    // `iterator`, as a nested List would.
                    let iterable_instance = if !is_iterable_item
                        && !is_list_native_method
                        && !item.is_lazy_match_value()
                        && matches!(
                            item.view(),
                            ValueView::Instance { .. } | ValueView::Mixin(..)
                        ) {
                        self.try_iterable_instance_items(item)?
                    } else {
                        None
                    };
                    if let Some(elems) = iterable_instance {
                        let list = iterable_instance_list(elems);
                        let (sub_result, _) = self.hyper_method_apply_recursive(
                            &list,
                            &method,
                            method_sym,
                            &item_args,
                            skip_native,
                        )?;
                        results.push(itemize_if_descended(&list, sub_result));
                    } else if steps_container && steps_in_place(item) {
                        let result =
                            self.hyper_step_nested(item, &method, method_sym, skip_native)?;
                        results.push(itemize_if_descended(item, result));
                    } else if bare_elements && !is_iterable_item {
                        return Err(
                            crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                                &method,
                                Some(item),
                            ),
                        );
                    } else if is_iterable_item && !is_list_native_method {
                        crate::vm::vm_stats::record_dispatch_entry_intercept(
                            "hypermethodcall",
                            "descend-recursive",
                        );
                        // Hyper methods descend recursively through nested
                        // Iterables (and Hash values) down to the leaves, and
                        // any in-place leaf mutation (e.g. `@a>>++` on nested
                        // arrays) is written back through every level.
                        let (sub_result, sub_mutated) = self.hyper_method_apply_recursive(
                            item,
                            &method,
                            method_sym,
                            &item_args,
                            skip_native,
                        )?;
                        let sub_result = itemize_if_descended(item, sub_result);
                        *item = sub_mutated;
                        results.push(sub_result);
                    } else if !skip_native
                        && item.is_nil()
                        && let Some((step, answer)) = self.nil_protocol_step(
                            &method,
                            &item_args,
                            crate::vm::vm_dispatch_protocol::NilSteps::VerdictsAndAbsorb,
                        )
                    {
                        // The `Nil` protocol steps (ADR-21132 D2), as on the
                        // scalar call: `(Nil,)».chars` is `Nil`'s own row,
                        // `(Nil,)».ast` is `Nil.FALLBACK`'s `Nil` -- grammar
                        // actions doing `@<op>».ast` over an absent capture
                        // rely on it (99problems P47).
                        crate::vm::vm_stats::record_dispatch_entry_intercept(
                            "hypermethodcall",
                            step.name(),
                        );
                        results.push(answer?);
                    } else {
                        let val = if !skip_native {
                            if let Some(native_result) =
                                self.try_native_method(item, method_sym, &item_args)
                            {
                                crate::vm::vm_stats::record_dispatch_entry_outcome(
                                    "hypermethodcall",
                                    "native",
                                );
                                match native_result {
                                    Ok(v) => v,
                                    // Resumable warn from a per-element native
                                    // method: use its carried resume value and
                                    // remember the warn to re-raise after the loop.
                                    Err(e) if collect_warns && e.is_warn() => {
                                        let rv = e.return_value.clone().unwrap_or(Value::NIL);
                                        if pending_warn.is_none() {
                                            pending_warn = Some(e);
                                        }
                                        rv
                                    }
                                    Err(e) => return Err(e),
                                }
                            } else {
                                crate::vm::vm_stats::record_dispatch_entry_outcome(
                                    "hypermethodcall",
                                    "user",
                                );
                                let (v, updated) = self.call_method_mut_with_temp_target(
                                    item, &method, item_args, idx,
                                )?;
                                *item = updated;
                                v
                            }
                        } else if user_method_on_instance {
                            // A user method on an object: the element is the
                            // invocant by value -- the method cannot rebind the
                            // element, and its attribute writes land in the
                            // object's shared attribute cell -- so dispatch it
                            // as `CallMethod` does a value receiver, without
                            // parking the element in a temp env binding for a
                            // write-back that cannot happen.
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "hypermethodcall",
                                "user",
                            );
                            element_untouched = true;
                            self.try_compiled_method_or_interpret_sym(
                                item.clone(),
                                method_sym,
                                item_args,
                            )?
                        } else {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "hypermethodcall",
                                "user",
                            );
                            let (v, updated) = self
                                .call_method_mut_with_temp_target(item, &method, item_args, idx)?;
                            *item = updated;
                            v
                        };
                        // A *nodal* method's result is that node's own value and
                        // stays one element: `(1, (2,3), (4,[5,6]))>>.Slip` is
                        // `((2 3) (4 [5 6]))`, not a flattened `(2 3 4 [5 6])`
                        // (roast S03-metaops/hyper.t "`.Slip` is nodal"). Only a
                        // leaf application slips.
                        // ADR-0058: a per-element `.map`/`.grep` hands back a
                        // Seq whose callback has not run; the result vector is
                        // read by pure code (`.gist`, the writeback below), so
                        // pull it here (`[[2,3],[4,[5,6]]]».map(* + 1)`,
                        // `roast/S03-metaops/hyper.t` ".map is nodal").
                        self.reify_map_grep_seq(&val)?;
                        if is_list_native_method {
                            results.push(val);
                        } else {
                            push_hyper_result(&mut results, val);
                        }
                    }
                }
            }
            // Re-wrap the element in its shared cell after writing any in-place
            // mutation back through it, so `existing.items` keeps the source
            // aliasing for the writeback below.
            // A user method on an object cannot rebind the element, so its
            // cell keeps whatever the method itself stored there.
            if let Some(cell) = hyper_cell {
                if !element_untouched {
                    cell.lock().unwrap().clone_from(item);
                }
                *item = Value::container_ref(cell);
            }
        }
        if let ValueView::Array(existing, kind) = target.view() {
            // No element changed (a pure method such as `@a».WHICH`): the
            // target already holds exactly these elements, so a writeback
            // would only swap in an equal copy of the array.
            let untouched = items.len() == existing.len()
                && items
                    .iter()
                    .zip(existing.iter())
                    .all(|(new, old)| new.nanbox_bits() == old.nanbox_bits());
            if untouched {
            } else if let Some(var) = target_var
                .as_ref()
                .filter(|v| v.starts_with('@') || v.starts_with('%'))
            {
                // Precise writeback to the *named* `@`-variable's binding only.
                // A bound variable holds a shared `ContainerRef` cell (e.g.
                // `$b := @a`): write the new array through the cell so aliases
                // observe it. A plain array binding is replaced (COW-detach), so
                // a copy `my @x = @a` keeps its own Arc and is NOT corrupted —
                // unlike the Arc-identity scan, which over-reaches COW copies.
                let new_arr = Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(items.clone())),
                    kind,
                );
                self.write_back_hyper_target_var(code, var, new_arr);
            } else {
                // Non-variable target (`@b[0]>>++`, `(1,2,3)>>.uc`): write back
                // in place through the target's `crate::gc::Gc<ArrayData>` so a hyper
                // mutation on a *nested* element reaches it (the read shares the
                // inner Arc with the slot holding it), plus the by-identity scan
                // for any top-level binding that COW-detached.
                // SAFETY: aliased in-place mutation of a shared container; see
                // `gc_contents_mut`. No borrow into this ArrayData is live
                // across the write.
                unsafe {
                    crate::value::gc_contents_mut(&existing).replace_items_raw(items.clone());
                }
                loan_env!(
                    self,
                    overwrite_array_items_by_identity_for_vm(&existing, items.clone(), kind,)
                );
            }
        }
        // Hash target: write any in-place per-value mutation back to the
        // original variable (e.g. `%h>>++` increments the stored values). The
        // returned hash (built from `results` below) carries the method return
        // values, which for postfix `++`/`--` differ from the new stored values.
        if let ValueView::Hash(existing) = target.view()
            && let Some(keys) = &hash_keys
        {
            let mut map = crate::value::user_key_map::with_capacity(keys.len());
            for (key, item) in keys.iter().zip(items.iter()) {
                map.insert(key.clone(), item.clone());
            }
            let new_hash = match hash_source
                .as_ref()
                .and_then(|source| hash_with_replaced_map(source, map))
            {
                Some(hash) => hash,
                None => return Err(RuntimeError::new("Hash hyper source disappeared")),
            };
            if let Some(var) = target_var
                .as_ref()
                .filter(|v| v.starts_with('@') || v.starts_with('%'))
            {
                // Precise writeback to the named `%`-variable (see the Array
                // arm); avoids corrupting a COW copy `my %g = %h`.
                self.write_back_hyper_target_var(code, var, new_hash);
            } else if target_was_itemized && let Some(var) = target_var.as_ref() {
                // A scalar-held container (`my $q = %p.item; $q>>++`): the
                // identity scan below only sees plain-Hash bindings, so it would
                // miss the `Scalar`-wrapped one and the increment would be lost.
                // Write it back by name, re-itemized — `$q` stays a `${...}`.
                self.write_back_hyper_target_var(code, var, new_hash.item());
            } else {
                self.overwrite_hash_bindings_by_identity(&existing, new_hash);
            }
        }
        // Preserve the container type of the target for QuantHash types: pair
        // the elements set aside above with the per-weight results.
        if let (Some(kind), Some(elems)) = (quant_kind, &quant_elems) {
            self.stack
                .push(rebuild_quanthash_hyper(kind, elems, &results));
            return Ok(());
        }
        // Hash target: rebuild a Hash pairing the original keys with the
        // per-value results.
        if let Some(keys) = hash_keys {
            let mut map = crate::value::user_key_map::with_capacity(keys.len());
            for (key, value) in keys.into_iter().zip(results) {
                map.insert(key, value);
            }
            let hash = match hash_source
                .as_ref()
                .and_then(|source| hash_with_replaced_map(source, map))
            {
                Some(hash) => hash,
                None => return Err(RuntimeError::new("Hash hyper source disappeared")),
            };
            self.stack.push(hash);
            return Ok(());
        }
        // A `Buf`/`Blob` keeps its type when every result is storable (#21517).
        if !method_is_nodal
            && pending_warn.is_none()
            && let ValueView::Instance { class_name, .. } = target.view()
            && crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
            && let Some(buf) = crate::value::value_buf::buf_from_hyper_results(class_name, &results)
        {
            self.stack.push(buf);
            return Ok(());
        }
        // Preserve the container type of the target: Array->Array, List->List.
        // Nodal methods (applied at the node level) always yield a List, even
        // when hypered over an Array (e.g. `[[2,3],[4,5]]>>.reverse` is a List).
        let result_kind = match target.view() {
            ValueView::Array(_, kind) if kind.is_real_array() && !method_is_nodal => {
                ArrayKind::Array
            }
            _ => ArrayKind::List,
        };
        let result = Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(results)),
            result_kind,
        );
        // A per-element native method raised a resumable warn: re-raise it once,
        // carrying the whole hyper result as the resume value, so an enclosing
        // `CONTROL { .resume }` (or the default warn handler) resumes the entire
        // expression. The HyperMethodCall opcode records the resume point.
        if let Some(mut warn) = pending_warn {
            warn.return_value = Some(result);
            return Err(warn);
        }
        self.stack.push(result);
        Ok(())
    }

    /// Recursively apply a (non-nodal) hyper method to a value, descending into
    /// nested Iterables and Hash values down to the leaves. Returns
    /// `(result, mutated)`: `result` mirrors the structure with the method
    /// return values, while `mutated` mirrors the structure with any in-place
    /// leaf mutations (e.g. `>>++`) applied at every level so the caller can
    /// write the changes back to the original container.
    fn hyper_method_apply_recursive(
        &mut self,
        item: &Value,
        method: &str,
        method_sym: Symbol,
        args: &[Value],
        skip_native: bool,
    ) -> Result<(Value, Value), RuntimeError> {
        // The descent follows the structure, so a list that contains itself
        // recurses without end: refuse with a catchable exception before the
        // native stack runs out (docs/security.md).
        if crate::native_stack::headroom_exhausted() {
            return Err(RuntimeError::new(
                crate::native_stack::DEEP_RECURSION_MESSAGE,
            ));
        }
        // An element that is an array slot's cell (`($x[0], $x[1])`, an
        // element read off a `Match`'s capture array) is dispatched on what it
        // holds, as the top-level loop does: handing the cell itself to the
        // leaf lookup left a `Match` unable to find `.made` / `.ast` / `.from`
        // (Net::NetRC's `...map({ ... })».made`). An in-place mutation of the
        // leaf (`@a>>++`) is written back through the cell. Tag-probed: this
        // runs per element.
        if item.is_container_ref()
            && let ValueView::ContainerRef(cell) = item.view()
        {
            let cell = cell.clone();
            let inner = cell.load();
            let (result, updated) =
                self.hyper_method_apply_recursive(&inner, method, method_sym, args, skip_native)?;
            if !crate::value::identity::values_identical(&updated, &inner) {
                crate::value::Value::store_through_cell(&cell, &updated);
            }
            return Ok((result, item.clone()));
        }
        match item.view() {
            ValueView::Array(elems, kind) => {
                let mut results = Vec::with_capacity(elems.len());
                let mut mutated = Vec::with_capacity(elems.len());
                for sub in elems.iter() {
                    let (r, m) = self.hyper_method_apply_recursive(
                        sub,
                        method,
                        method_sym,
                        args,
                        skip_native,
                    )?;
                    push_hyper_result(&mut results, itemize_if_descended(sub, r));
                    mutated.push(m);
                }
                Ok((
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                        kind,
                    ),
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(mutated)),
                        kind,
                    ),
                ))
            }
            ValueView::Seq(elems) => {
                let mut results = Vec::with_capacity(elems.len());
                let mut mutated = Vec::with_capacity(elems.len());
                for sub in elems.iter() {
                    let (r, m) = self.hyper_method_apply_recursive(
                        sub,
                        method,
                        method_sym,
                        args,
                        skip_native,
                    )?;
                    push_hyper_result(&mut results, itemize_if_descended(sub, r));
                    mutated.push(m);
                }
                Ok((
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                        ArrayKind::List,
                    ),
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(mutated)),
                        ArrayKind::List,
                    ),
                ))
            }
            ValueView::Slip(elems) => {
                let mut results = Vec::with_capacity(elems.len());
                let mut mutated = Vec::with_capacity(elems.len());
                for sub in elems.iter() {
                    let (r, m) = self.hyper_method_apply_recursive(
                        sub,
                        method,
                        method_sym,
                        args,
                        skip_native,
                    )?;
                    push_hyper_result(&mut results, itemize_if_descended(sub, r));
                    mutated.push(m);
                }
                Ok((
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                        ArrayKind::List,
                    ),
                    Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(mutated)),
                        ArrayKind::List,
                    ),
                ))
            }
            ValueView::Hash(map) => {
                let keys: Vec<String> = map.keys().cloned().collect();
                let mut res_map = crate::value::user_key_map::with_capacity(keys.len());
                let mut mut_map = crate::value::user_key_map::with_capacity(keys.len());
                for k in keys {
                    let v = map.get(&k).cloned().unwrap_or(Value::NIL);
                    let (r, m) = self.hyper_method_apply_recursive(
                        &v,
                        method,
                        method_sym,
                        args,
                        skip_native,
                    )?;
                    res_map.insert(k.clone(), itemize_if_descended(&v, r));
                    mut_map.insert(k, m);
                }
                let Some(result_hash) = hash_with_replaced_map(item, res_map) else {
                    return Err(RuntimeError::new("Hash hyper source disappeared"));
                };
                let Some(mutated_hash) = hash_with_replaced_map(item, mut_map) else {
                    return Err(RuntimeError::new("Hash hyper source disappeared"));
                };
                Ok((result_hash, mutated_hash))
            }
            ValueView::Instance { .. } | ValueView::Mixin(..)
                if !is_nodal_list_method(crate::qualified::last_segment(method_sym).as_str())
                    && let Some(elems) = self.try_iterable_instance_items(item)? =>
            {
                // A user class that composes `Iterable` is walked through its
                // `iterator`, like any nested list (`$adam.kids>>.kids>>.value`
                // over Red's `ResultSeq`). The instance itself is not mutated.
                let list = iterable_instance_list(elems);
                let (result, _) = self.hyper_method_apply_recursive(
                    &list,
                    method,
                    method_sym,
                    args,
                    skip_native,
                )?;
                Ok((result, item.clone()))
            }
            _ => {
                // Leaf: apply the method, mirroring the non-recursive leaf path.
                // Nil absorbs methods it does not define (Raku's `Nil.FALLBACK`);
                // see the matching branch in `exec_hyper_method_call_op`.
                if !skip_native
                    && item.is_nil()
                    && let Some((_, answer)) = self.nil_protocol_step(
                        method,
                        args,
                        crate::vm::vm_dispatch_protocol::NilSteps::VerdictsAndAbsorb,
                    )
                {
                    return Ok((answer?, item.clone()));
                }
                if !skip_native
                    && let Some(native_result) = self.try_native_method(item, method_sym, args)
                {
                    let v = native_result?;
                    // Native methods do not mutate the receiver: the mutated
                    // value is the original leaf unchanged.
                    return Ok((v, item.clone()));
                }
                let (v, updated) =
                    self.call_method_mut_with_temp_target(item, method, args.to_vec(), 0)?;
                Ok((v, updated))
            }
        }
    }

    /// `>>++` / `>>--` below the top level: step the containers `item`'s
    /// elements live in and answer the old values. An element with no
    /// container is refused, as rakudo's `rw` candidates refuse it.
    // Cost: O(e), e = leaves below `item`.
    fn hyper_step_nested(
        &mut self,
        item: &Value,
        method: &str,
        method_sym: Symbol,
        skip_native: bool,
    ) -> Result<Value, RuntimeError> {
        // As in `hyper_method_apply_recursive`: a list that contains itself.
        if crate::native_stack::headroom_exhausted() {
            return Err(RuntimeError::new(
                crate::native_stack::DEEP_RECURSION_MESSAGE,
            ));
        }
        if item.is_container_ref()
            && let ValueView::ContainerRef(cell) = item.view()
        {
            let inner = cell.load();
            if steps_in_place(&inner) {
                return self.hyper_step_nested(&inner, method, method_sym, skip_native);
            }
            let (old, updated) =
                self.hyper_method_apply_recursive(item, method, method_sym, &[], skip_native)?;
            drop(updated);
            return Ok(old);
        }
        let (elements, kind) = match item.view() {
            ValueView::Array(elements, kind) => match Self::array_element_cells(item) {
                Some(cells) => (cells, kind),
                None => (elements.to_vec(), kind),
            },
            ValueView::Seq(elements) => (elements.to_vec(), ArrayKind::List),
            ValueView::Slip(elements) => (elements.to_vec(), ArrayKind::List),
            ValueView::Hash(_) => {
                return Ok(self
                    .hyper_method_apply_recursive(item, method, method_sym, &[], skip_native)?
                    .0);
            }
            _ => {
                return Err(
                    crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                        method,
                        Some(item),
                    ),
                );
            }
        };
        let mut results = Vec::with_capacity(elements.len());
        for element in &elements {
            let old = self.hyper_step_nested(element, method, method_sym, skip_native)?;
            push_hyper_result(&mut results, itemize_if_descended(element, old));
        }
        Ok(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(results)),
            kind,
        ))
    }

    /// Recursively apply a *callable* (`>>.&sub` / `>>.&{block}`) to a value,
    /// descending into nested Iterables and Hash values down to the leaves. A
    /// callable hyper is never nodal, so — unlike a method hyper — it always
    /// recurses. Mirrors `hyper_method_apply_recursive`'s descend/itemize rules.
    fn hyper_sub_apply_recursive(
        &mut self,
        callable: &Value,
        item: &Value,
        extra_args: &[Value],
        modifier: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        match item.view() {
            ValueView::Array(elems, kind) => {
                let mut results = Vec::with_capacity(elems.len());
                for sub in elems.iter() {
                    let r = self.hyper_sub_apply_recursive(callable, sub, extra_args, modifier)?;
                    push_hyper_result(&mut results, itemize_if_descended(sub, r));
                }
                Ok(Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                    kind,
                ))
            }
            ValueView::Seq(elems) => {
                let mut results = Vec::with_capacity(elems.len());
                for sub in elems.iter() {
                    let r = self.hyper_sub_apply_recursive(callable, sub, extra_args, modifier)?;
                    push_hyper_result(&mut results, itemize_if_descended(sub, r));
                }
                Ok(Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                    ArrayKind::List,
                ))
            }
            ValueView::Slip(elems) => {
                let mut results = Vec::with_capacity(elems.len());
                for sub in elems.iter() {
                    let r = self.hyper_sub_apply_recursive(callable, sub, extra_args, modifier)?;
                    push_hyper_result(&mut results, itemize_if_descended(sub, r));
                }
                Ok(Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                    ArrayKind::List,
                ))
            }
            ValueView::Hash(map) => {
                let keys: Vec<String> = map.keys().cloned().collect();
                let mut res_map = crate::value::user_key_map::with_capacity(keys.len());
                for k in keys {
                    let v = map.get(&k).cloned().unwrap_or(Value::NIL);
                    let r = self.hyper_sub_apply_recursive(callable, &v, extra_args, modifier)?;
                    res_map.insert(k, itemize_if_descended(&v, r));
                }
                hash_with_replaced_map(item, res_map)
                    .ok_or_else(|| RuntimeError::new("Hash hyper source disappeared"))
            }
            _ => {
                // Leaf: invoke the callable with the element as the first argument.
                let mut call_args = Vec::with_capacity(extra_args.len() + 1);
                call_args.push(item.clone());
                call_args.extend_from_slice(extra_args);
                match modifier {
                    Some("?") => Ok(self
                        .vm_call_on_value(callable.clone(), call_args, None)
                        .unwrap_or_else(|_| Value::package(crate::symbol::wk::any()))),
                    Some("+") => {
                        let val = self.vm_call_on_value(callable.clone(), call_args, None)?;
                        Ok(Value::array(vec![val]))
                    }
                    Some("*") => match self.vm_call_on_value(callable.clone(), call_args, None) {
                        Ok(v) => Ok(Value::array(vec![v])),
                        Err(_) => Ok(Value::array(vec![])),
                    },
                    _ => self.vm_call_on_value(callable.clone(), call_args, None),
                }
            }
        }
    }

    // Cost: O(n), n = elements of a deferred Seq source (reified once).
    /// Mark a Seq hyper target as consumed (single-use semantics), reifying a
    /// deferred source first if needed, so the static `hyper_source_items`
    /// reader sees its elements (ADR-0058: `take` hands a genuinely deferred
    /// source's elements to the caller instead of storing them, see
    /// `SeqBody::store_taken_elements`).
    fn consume_hyper_seq_target(&mut self, target: &Value) -> Result<(), RuntimeError> {
        if let ValueView::Seq(body) = target.view() {
            let body = std::sync::Arc::clone(&body);
            let (items, _) = self.take_seq_body(&body)?;
            body.store_taken_elements(items);
        }
        Ok(())
    }

    /// `OpCode::HyperMethodCallDynamic` (`@a>>."$name"()`, `@a>>.&f`). Owns
    /// only the name resolution: a method name dispatches through the
    /// `HyperMethodCall` body with the run-time spelling (as a quoted name --
    /// a run-time name is never a compile-time macro), so the two cannot
    /// drift (#9454); a Callable is applied here. Stack: `[.., target, name,
    /// args...]`.
    pub(super) fn exec_hyper_method_call_dynamic_op(
        &mut self,
        code: &CompiledCode,
        arity: u32,
        modifier_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let Some(name_pos) = self
            .stack
            .len()
            .checked_sub(arity as usize + 1)
            .filter(|&p| p >= 1)
        else {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in HyperMethodCallDynamic",
            ));
        };
        let name_val = self.stack[name_pos].clone();
        if let Some(callable_name) = self.types.hyper_dynamic_callable_name(&name_val) {
            return self.exec_hyper_callable_call(
                code,
                callable_name,
                arity,
                modifier_idx,
                arg_sources_idx,
            );
        }
        self.stack.remove(name_pos);
        let method = name_val.to_string_value();
        self.exec_hyper_method_call_named_op(
            code,
            MethodName::dynamic(&method),
            arity,
            modifier_idx,
            None,
            arg_sources_idx,
        )
    }

    /// `@a>>.&callable(args)`: apply a Callable to each element (deepmap, or
    /// node level for a nodal callable). Stack: `[.., target, callable,
    /// args...]`.
    fn exec_hyper_callable_call(
        &mut self,
        code: &CompiledCode,
        callable_name: String,
        arity: u32,
        modifier_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let modifier = modifier_idx.map(|idx| crate::vm::vm_value_helpers::const_str(code, idx));
        let arity = arity as usize;
        if self.stack.len() < arity + 2 {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in HyperMethodCallDynamic",
            ));
        }
        let start = self.stack.len() - arity;
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // ADR-0054 S3: spread only the `|EXPR` positions (see the matching
        // comment in `exec_hyper_method_call_op`). Previously this opcode
        // never spread a slip argument at all -- neither `|EXPR` nor a value
        // merely evaluating to a Slip -- so this also fixes the former
        // under-flattening of `@a>>.$method(|@x)`.
        let (args, _arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax(
            code,
            raw_args,
            arg_sources_idx,
            None,
        );
        let name_val = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in HyperMethodCallDynamic name")
        })?;
        let target = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in HyperMethodCallDynamic target")
        })?;
        let (target, _target_was_itemized) = hyper_target(target);
        self.consume_hyper_seq_target(&target)?;
        // Force a not-yet-cached lazy list before reading its items (mirrors
        // the non-dynamic `exec_hyper_method_call_op`; see its comment).
        let target = match target.view() {
            ValueView::LazyList(ll) if !ll.is_genuinely_lazy() || ll.pipe_bottoms_out_finite() => {
                Value::seq(self.force_lazy_list_vm(&ll)?)
            }
            _ => target,
        };
        // Hyper on a Hash applies to each *value*, preserving the keys, and
        // yields a Hash (mirrors the non-dynamic `exec_hyper_method_call_op`).
        let hash_source = if matches!(target.view(), ValueView::Hash(..)) {
            Some(target.clone())
        } else {
            None
        };
        let hash_keys: Option<Vec<String>> = if let ValueView::Hash(map) = target.view() {
            Some(map.keys().cloned().collect())
        } else {
            None
        };
        let mut items = if let (Some(keys), ValueView::Hash(map)) = (&hash_keys, target.view()) {
            keys.iter()
                .map(|k| map.get(k).cloned().unwrap_or(Value::NIL))
                .collect()
        } else {
            hyper_source_items(&target)
        };
        // A QuantHash target hypers over its *weights* (mirrors the non-dynamic
        // `exec_hyper_method_call_op`); see `QuantHashHyper`.
        let quant_kind = quanthash_hyper_kind(&target);
        let quant_elems = quant_kind.map(|kind| {
            let (elems, weights) = split_quanthash_items(kind, &items);
            items = weights;
            elems
        });
        let mut results = Vec::with_capacity(items.len());
        for item in items.iter_mut() {
            let item_args = args.clone();
            // A `>>.&callable` hyper descends to the leaves (deepmap) UNLESS the
            // callable is *nodal* (`>>.&elems`, `>>.&reverse`, ...), which applies
            // at the node level like `>>.elems`. A block or a plain sub is not
            // nodal and always descends. Nodality follows Raku's `is nodal` trait;
            // mutsu does not yet store that trait on a user `Sub` (it is parsed
            // and discarded), so we approximate it by name: a callable whose name
            // is in the nodal built-in set is treated as nodal. This gets the
            // built-in routines and the `sub elems is nodal` shadow right; an
            // anonymous block has an empty name and always descends.
            // TODO: store the `is nodal` trait on SubData and read it here, so a
            // plain `sub foo` never counts as nodal and a custom `sub bar is
            // nodal` (non-builtin name) does.
            let callable_is_nodal = is_nodal_list_method(&callable_name);
            if callable_is_nodal {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "hypermethodcalldynamic",
                    "callable-nodal",
                );
                // Node level: apply the callable to each top-level element.
                let mut call_args = Vec::with_capacity(item_args.len() + 1);
                call_args.push(item.clone());
                call_args.extend(item_args);
                let val = match modifier {
                    Some("?") => self
                        .vm_call_on_value(name_val.clone(), call_args, None)
                        .unwrap_or_else(|_| Value::package(crate::symbol::wk::any())),
                    Some("+") => Value::array(vec![self.vm_call_on_value(
                        name_val.clone(),
                        call_args,
                        None,
                    )?]),
                    Some("*") => match self.vm_call_on_value(name_val.clone(), call_args, None) {
                        Ok(v) => Value::array(vec![v]),
                        Err(_) => Value::array(vec![]),
                    },
                    _ => self.vm_call_on_value(name_val.clone(), call_args, None)?,
                };
                results.push(val);
                continue;
            }
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "hypermethodcalldynamic",
                "callable-descend",
            );
            let r = self.hyper_sub_apply_recursive(&name_val, item, &item_args, modifier)?;
            push_hyper_result(&mut results, itemize_if_descended(item, r));
        }
        if let ValueView::Array(existing, kind) = target.view() {
            // In-place write back through the target's `crate::gc::Gc<ArrayData>` so a
            // nested-element hyper mutation reaches the element (see the twin
            // site in `exec_hyper_method_call_op`).
            // SAFETY: aliased in-place mutation of a shared container; see
            // `gc_contents_mut`.
            unsafe {
                crate::value::gc_contents_mut(&existing).replace_items_raw(items.clone());
            }
            loan_env!(
                self,
                overwrite_array_items_by_identity_for_vm(&existing, items.clone(), kind,)
            );
        }
        // Preserve the container type of the target for QuantHash types
        if let (Some(kind), Some(elems)) = (quant_kind, &quant_elems) {
            self.stack
                .push(rebuild_quanthash_hyper(kind, elems, &results));
            return Ok(());
        }
        // A Hash target reassembles into a Hash, pairing each key with its result.
        if let Some(keys) = hash_keys {
            let mut map = crate::value::user_key_map::with_capacity(keys.len());
            for (key, value) in keys.into_iter().zip(results) {
                map.insert(key, value);
            }
            let hash = match hash_source
                .as_ref()
                .and_then(|source| hash_with_replaced_map(source, map))
            {
                Some(hash) => hash,
                None => return Err(RuntimeError::new("Hash hyper source disappeared")),
            };
            self.stack.push(hash);
            return Ok(());
        }
        // A `Buf`/`Blob` keeps its type when every result is storable (#21517).
        if !is_nodal_list_method(&callable_name)
            && let ValueView::Instance { class_name, .. } = target.view()
            && crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
            && let Some(buf) = crate::value::value_buf::buf_from_hyper_results(class_name, &results)
        {
            self.stack.push(buf);
            return Ok(());
        }
        // Preserve the container type of the target: Array->Array, List->List
        let result_kind = match target.view() {
            ValueView::Array(_, kind) if kind.is_real_array() => ArrayKind::Array,
            _ => ArrayKind::List,
        };
        self.stack.push(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(results)),
            result_kind,
        ));
        Ok(())
    }
}

/// The container a hyper walks, with any itemization stripped.
///
/// Itemization is a property of the container a value *sits in*, not of the
/// thing `>>` is walking, so Rakudo hypers straight through it: `$g>>.Str`
/// on `my $g = ${a => 1, b => 2}` is a Hash of stringified values, exactly
/// as `%h>>.Str` is. mutsu itemizes a non-Array container by wrapping it in
/// a `Scalar` (`Value::item`), which no container gate below matches — the
/// Hash-keys gate missed, the QuantHash arms missed, and the target fell
/// through to the generic element path, where an itemized value is a single
/// element. So the whole hash was stringified and wrapped in a one-element
/// list.
///
/// The itemized-*list* twin needs nothing here: an itemized Array carries a
/// kind flag rather than a wrapper, and `hyper_source_items` already asks for
/// its own elements. Per-element itemization is likewise untouched —
/// `itemize_if_descended` restores it on each result.
/// Returns the unwrapped container and whether it *was* itemized, which a
/// mutating hyper needs to restore when it writes the result back to a
/// scalar-held target (`$q>>++` leaves `$q` itemized).
fn hyper_target(target: Value) -> (Value, bool) {
    let was_itemized = matches!(target.view(), ValueView::Scalar(..));
    (target.into_descalarized(), was_itemized)
}

/// The elements an `Iterable` instance's `iterator` produced, as a List.
// Cost: O(n), n = elements.
fn iterable_instance_list(elems: Vec<Value>) -> Value {
    Value::array_with_kind(
        crate::gc::Gc::new(crate::value::ArrayData::new(elems)),
        crate::value::ArrayKind::List,
    )
}

impl crate::runtime::type_state::TypeState {
    /// Whether a dynamic hyper call's name operand is a Callable (`>>.&f`,
    /// `>>.$code`, a `CALL-ME` instance) rather than a method name, and the
    /// callable's name when it is (empty for an anonymous one).
    fn hyper_dynamic_callable_name(&mut self, name_val: &Value) -> Option<String> {
        method_value_callable_name(name_val).or_else(|| {
            // An instance that provides CALL-ME is callable even though it has
            // no Sub/Routine name to extract. Keep it on the callable hyper
            // path instead of stringifying the instance into a method name.
            let ValueView::Instance { class_name, .. } = name_val.view() else {
                return None;
            };
            let class_name = class_name.resolve();
            self.class_has_method(&class_name, "CALL-ME")
                .then(String::new)
        })
    }
}

/// Whether an element of `target` that is not a cell has no container: a List,
/// a Range or a Seq holds bare values, an Array does not.
// Cost: O(1).
fn holds_bare_elements(target: &Value) -> bool {
    match target.view() {
        ValueView::Array(_, kind) => matches!(kind, ArrayKind::List | ArrayKind::ItemList),
        ValueView::Seq(_) | ValueView::Slip(_) => true,
        _ => target.is_range(),
    }
}

/// Whether `>>++` descends into `item` through its elements' own containers: a
/// nested List, Seq or Array, but not one with native or multi-dimensional
/// storage, whose elements have no cells to hand out.
// Cost: O(1).
fn steps_in_place(item: &Value) -> bool {
    match item.view() {
        ValueView::Array(_, ArrayKind::List | ArrayKind::ItemList)
        | ValueView::Seq(_)
        | ValueView::Slip(_) => true,
        ValueView::Array(..) => Interpreter::promotable_array_len(item).is_some(),
        _ => false,
    }
}
