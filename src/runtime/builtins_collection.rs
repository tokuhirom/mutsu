use super::*;
use crate::value::ValueMap;
use std::collections::HashMap as StdHashMap;

/// Format the result of `first()` according to its adverb (`:k`, `:kv`, `:p`).
// Cost: O(1).
pub(crate) fn format_first_result(
    idx: usize,
    value: Value,
    form: crate::runtime::methods_collection_ops::GrepAdverb,
) -> Value {
    use crate::runtime::methods_collection_ops::GrepAdverb;
    match form {
        GrepAdverb::K => Value::int(idx as i64),
        GrepAdverb::Kv => Value::array(vec![Value::int(idx as i64), value]),
        GrepAdverb::P => Value::value_pair(Value::int(idx as i64), value),
        GrepAdverb::V => value,
    }
}

/// `val` of one string: an allomorph when it spells a number, else the string.
/// The routine a program calls is [`Interpreter::builtin_val_routine`].
// Cost: O(d^2) for a d-digit integer string (num-bigint radix parse), O(n)
// otherwise, n = chars of the argument.
pub(crate) fn builtin_val(args: &[Value]) -> Value {
    let arg = match args.first() {
        Some(v) => v,
        None => return Value::NIL,
    };
    // The text of a plain string is read where it is, and a string that
    // spells no number is handed back as it came.
    let text = match arg.view() {
        ValueView::Str(text) => Some(text),
        _ => None,
    };
    let (original, plain) = match &text {
        Some(text) => (std::borrow::Cow::Borrowed(text.as_str()), arg.clone()),
        None => {
            let shown = arg.to_string_value();
            let plain = Value::str(shown.clone());
            (std::borrow::Cow::Owned(shown), plain)
        }
    };
    let word = original.trim();
    // Whitespace *around* a number is fine (`val(" 42 ")` is `IntStr.new(42, " 42 ")`),
    // but a non-empty all-whitespace string is not numeric at all — rakudo
    // returns a plain `Str` for `val(" ")`, `val("\t")`, `val("\n")`. Only the
    // genuinely EMPTY string numifies, to `IntStr.new(0, "")`. Without this
    // guard the trim above turned every whitespace argument into that same
    // `0`, which `sub MAIN(:$y)` then reported for `-y= ` (roast
    // S06-other/main-usage.t).
    if word.is_empty() && !original.is_empty() {
        return plain;
    }

    fn make_allomorphic(val: Value, original: Value) -> Value {
        let mut mixins = ValueMap::default();
        // Store the original string (with whitespace) as the Str component
        mixins.insert("Str".to_string(), original);
        Value::mixin(val, mixins)
    }

    // Use the comprehensive Raku numeric string parser
    if let Some(numeric) = crate::runtime::str_numeric::parse_raku_str_to_numeric(&original) {
        return make_allomorphic(numeric, plain);
    }

    // Plain string (not parseable as a number)
    plain
}

/// The elements one argument of `set` / `bag` / `mix` contributes: the
/// arguments of a `*@` slurpy flatten recursively through non-itemized lists
/// (`set((1, (2, 3)))` has three elements; `set([1, [2, 3]])` keeps the inner
/// Array whole).
// Cost: O(e), e = nested elements.
fn slurpy_elements(arg: &Value) -> Vec<Value> {
    let mut out = Vec::new();
    crate::runtime::types::flatten_into_slurpy(std::slice::from_ref(arg), &mut out);
    out
}

/// `set`, `bag` and `mix` take elements only: `bag(a => 2)` passes a named
/// argument, which none of their candidates has.
// Cost: O(a), a = arguments.
fn refuse_named_elements(name: &str, args: &[Value]) -> Result<(), RuntimeError> {
    if args.iter().any(|a| matches!(a.view(), ValueView::Pair(..))) {
        return Err(crate::runtime::undefined_numeric::routine_no_match(name, args));
    }
    Ok(())
}

impl Interpreter {
    pub(super) fn builtin_end(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.len() != 1 {
            let msg = format!(
                "Calling end({}) will never work with signature of the proto ($, *%)",
                std::iter::repeat_n("Int", args.len())
                    .collect::<Vec<_>>()
                    .join(", ")
            );
            let mut attrs = StdHashMap::new();
            attrs.insert("message".to_string(), Value::str(msg.clone()));
            let ex = Value::make_instance(crate::sym!("X::TypeCheck::Argument"), attrs);
            let mut err = RuntimeError::new(msg);
            err.exception = Some(Box::new(ex));
            return Err(err);
        }
        let elems = self.builtin_elems(args)?;
        match elems.view() {
            ValueView::Int(n) => Ok(Value::int(n - 1)),
            _ => Ok(Value::int(0)),
        }
    }

    pub(super) fn builtin_elems(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.len() != 1 {
            let msg = format!(
                "Calling elems({}) will never work with signature of the proto ($, *%)",
                std::iter::repeat_n("Int", args.len())
                    .collect::<Vec<_>>()
                    .join(", ")
            );
            let mut attrs = StdHashMap::new();
            attrs.insert("message".to_string(), Value::str(msg.clone()));
            let ex = Value::make_instance(crate::sym!("X::TypeCheck::Argument"), attrs);
            let mut err = RuntimeError::new(msg);
            err.exception = Some(Box::new(ex));
            return Err(err);
        }
        // `elems($x)` is defined as `$x.elems`; delegate to the single `.elems`
        // method impl rather than keep a second copy that drifted (it counted Str
        // chars instead of 1, missed Seq, and force-counted lazy lists that raku
        // rejects with X::Cannot::Lazy). The method dispatch still forces
        // gather-sourced lazy lists via its interpreter slow path.
        self.call_method_with_values(args[0].clone(), "elems", vec![])
    }

    /// The arguments of a set or bag constructor with their elements here: a
    /// finite closure sequence forced, and each deferred Seq inside a list
    /// argument run, since the flattening that follows is pure (#23268).
    // Cost: O(e) plus the pulls, e = nested elements.
    fn reify_finite_closure_args(&mut self, args: &[Value]) -> Result<Vec<Value>, RuntimeError> {
        args.iter()
            .map(|arg| match arg.view() {
                ValueView::LazyList(list) if list.has_finite_closure_endpoint() => {
                    self.force_lazy_list_vm(&list).map(Value::seq)
                }
                _ => {
                    self.pull_nested_slurpy_seqs(arg, true)?;
                    Ok(arg.clone())
                }
            })
            .collect()
    }

    pub(super) fn builtin_set(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        refuse_named_elements("set", args)?;
        let args = self.reify_finite_closure_args(args)?;
        // Check for lazy inputs
        for arg in &args {
            if Self::is_lazy_for_coerce(arg) {
                return Err(RuntimeError::cannot_lazy_what("Set"));
            }
        }
        // Elements become store keys below; resolve user `WHICH` first
        // (see `runtime::which_identity`).
        self.warm_which_identity_all(&args);
        let mut elems = HashSet::new();
        let mut original_keys = ValueMap::default();

        let insert_value =
            |val: &Value, elems: &mut HashSet<String>, original_keys: &mut ValueMap| {
                crate::runtime::utils::quanthash_insert_set(elems, original_keys, val);
            };

        for arg in &args {
            match arg.view() {
                // Itemized arrays ($[...]) are treated as a single element
                ValueView::Array(_, kind) if kind.is_itemized() => {
                    insert_value(arg, &mut elems, &mut original_keys);
                }
                // Regular arrays are flattened, nested lists included
                ValueView::Array(..) => {
                    for item in slurpy_elements(arg) {
                        insert_value(&item, &mut elems, &mut original_keys);
                    }
                }
                // A bare hash is decomposed into its pairs; an itemized one
                // (`$(%h)`, `%h.item`) is a single element, like `$[...]` above
                ValueView::Hash(_) if !arg.hash_is_itemized() => {
                    for pair in arg.hash_pairs().unwrap_or_default() {
                        insert_value(&pair, &mut elems, &mut original_keys);
                    }
                }
                // A Seq (e.g. from `.map`/`.comb`) is a list of elements, not one
                // opaque value — flatten it like a regular array.
                ValueView::Seq(_) | ValueView::HyperSeq(_) | ValueView::RaceSeq(_) => {
                    for item in slurpy_elements(arg) {
                        insert_value(&item, &mut elems, &mut original_keys);
                    }
                }
                // A (finite) Range is a list of its values
                _ if arg.is_range() => {
                    for item in slurpy_elements(arg) {
                        insert_value(&item, &mut elems, &mut original_keys);
                    }
                }
                _ => {
                    insert_value(arg, &mut elems, &mut original_keys);
                }
            }
        }
        Ok(Value::set_typed(elems, original_keys))
    }

    /// The *capitalised* QuantHash coercion functions — `Set(...)`,
    /// `SetHash(...)`, `Bag(...)`, `BagHash(...)`, `Mix(...)`, `MixHash(...)`.
    ///
    /// Rakudo spells these `multi sub Mix(+@a) { @a.Mix }`: the arguments are
    /// slurped into a list and that *list is coerced*, so a positional `Pair`
    /// argument contributes `key => weight` and a nested QuantHash spills its
    /// own pairs. That is deliberately NOT the lowercase `mix(+@a) {
    /// Mix.new(@a) }` family, where every element (`Pair`s included) stays an
    /// opaque key of weight 1 — which is what `builtin_set` / `builtin_bag` /
    /// `builtin_mix` implement, and which stays correct for `set`/`bag`/`mix`.
    ///
    /// Sharing the `new`-flavoured builders between both spellings is what made
    /// `MixHash(2 => 2, 4)` read as the two opaque keys `2 => 2` and `4`
    /// instead of `2(2) 4(1)` — which in turn made every weighted set operator
    /// over such an operand produce garbage. Routing the coercion spelling
    /// through the same `quanthash_coerce` builders the `.Mix`/`.Bag`/`.Set`
    /// *methods* already use keeps one implementation per operation.
    pub(super) fn builtin_quanthash_coerce(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // `BagHash($bag-hash)` is the object itself, as `.BagHash` is (#23278).
        if let [one] = args {
            let held = one.deref_container();
            if matches!(
                (name, held.view()),
                ("SetHash", ValueView::Set(_, true))
                    | ("BagHash", ValueView::Bag(_, true))
                    | ("MixHash", ValueView::Mix(_, true))
            ) {
                return Ok(held);
            }
            // So is `Set(1..3)`: a range, a buffer and a match list their
            // elements. An endless range is refused there too.
            let one_list = held.is_range()
                || held.is_match_instance()
                || matches!(held.view(), ValueView::Instance { class_name, .. }
                    if crate::value::buf_class_names::is_buf_like_class(class_name.as_str()));
            if one_list {
                return self.call_method_with_values(held, name, Vec::new());
            }
            // `Set($bag)` is `$bag.Set`, not a Set of that one Bag.
            let coerced = match (name, held.descalarize().view()) {
                (_, ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)) => {
                    use crate::builtins::quanthash_coerce::{to_bag, to_mix, to_mixhash, to_set};
                    let held = held.descalarize().clone();
                    Some(match name {
                        "Set" | "SetHash" => to_set(held, name),
                        "Bag" | "BagHash" => to_bag(held, name),
                        "Mix" => to_mix(held, name),
                        _ => to_mixhash(held),
                    }?)
                }
                _ => None,
            };
            // So is `Set($x)` of an object that lists itself.
            let elements = match held.descalarize().view() {
                ValueView::Instance { .. } => {
                    let object = held.descalarize().clone();
                    match self.try_iterable_instance_items(&object)? {
                        Some(items) => Some(Value::array(items)),
                        None => self.own_list_of_object(&object)?,
                    }
                }
                _ => None,
            };
            if let Some(elements) = elements {
                return self.call_method_with_values(elements, name, Vec::new());
            }
            if let Some(coerced) = coerced {
                return Ok(crate::runtime::utils::with_set_mutability(
                    coerced,
                    name.ends_with("Hash"),
                ));
            }
        }
        let args = self.reify_finite_closure_args(args)?;
        // The keying layer below is interpreter-free, so resolve any
        // user-defined `WHICH` identities here, before the elements become
        // store keys (see `runtime::which_identity`).
        self.warm_which_identity_all(&args);
        // `+@a` slurps the arguments into a List, and it is that List which is
        // coerced — so a lone `Mix(@a)` still flattens `@a` (a List element
        // spills in list context) while `Mix($p)` keeps an itemized Pair whole.
        let list = Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(args)),
            crate::value::ArrayKind::List,
        );
        use crate::builtins::quanthash_coerce;
        match name {
            "Set" => quanthash_coerce::to_set(list, "Set"),
            "SetHash" => quanthash_coerce::to_set(list, "SetHash")
                .map(|v| crate::runtime::utils::with_set_mutability(v, true)),
            "Bag" => quanthash_coerce::to_bag(list, "Bag"),
            "BagHash" => quanthash_coerce::to_bag(list, "BagHash")
                .map(|v| crate::runtime::utils::with_set_mutability(v, true)),
            "Mix" => quanthash_coerce::to_mix(list, "Mix"),
            _ => quanthash_coerce::to_mixhash(list),
        }
    }

    pub(super) fn builtin_bag(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        refuse_named_elements("bag", args)?;
        let args = self.reify_finite_closure_args(args)?;
        // Check for lazy inputs
        for arg in &args {
            if Self::is_lazy_for_coerce(arg) {
                return Err(RuntimeError::cannot_lazy_what("Bag"));
            }
        }
        // Elements become store keys below; resolve user `WHICH` first
        // (see `runtime::which_identity`).
        self.warm_which_identity_all(&args);
        // The `bag` function counts occurrences of each element.
        // Unlike .Bag coercion, `bag` does NOT decompose pairs into key=>count.
        // Each element (including pairs) is treated as an opaque value to count.
        let mut counts: HashMap<String, i64> = HashMap::new();
        let mut original_keys: ValueMap = ValueMap::default();

        fn add_item(counts: &mut HashMap<String, i64>, original_keys: &mut ValueMap, item: &Value) {
            let (key, elem) = crate::runtime::utils::quanthash_elem_entry(item);
            crate::runtime::utils::record_quanthash_original(original_keys, &key, &elem);
            *counts.entry(key).or_insert(0) += 1;
        }

        for arg in &args {
            match arg.view() {
                // Itemized arrays/hashes are single elements
                ValueView::Array(_, kind) if kind.is_itemized() => {
                    add_item(&mut counts, &mut original_keys, arg);
                }
                // Regular arrays are flattened, nested lists included
                ValueView::Array(..) => {
                    for item in slurpy_elements(arg) {
                        add_item(&mut counts, &mut original_keys, &item);
                    }
                }
                // A bare hash is flattened into its pairs (each pair is a single
                // element); an itemized one is a single element
                ValueView::Hash(_) if !arg.hash_is_itemized() => {
                    for pair in arg.hash_pairs().unwrap_or_default() {
                        add_item(&mut counts, &mut original_keys, &pair);
                    }
                }
                // QuantHash types are single elements
                ValueView::Set(_, _) | ValueView::Bag(_, _) | ValueView::Mix(_, _) => {
                    add_item(&mut counts, &mut original_keys, arg);
                }
                // A Seq (e.g. from `.map`/`.comb`) is a list of elements, not one
                // opaque value — flatten it like a regular array.
                ValueView::Seq(_) | ValueView::HyperSeq(_) | ValueView::RaceSeq(_) => {
                    for item in slurpy_elements(arg) {
                        add_item(&mut counts, &mut original_keys, &item);
                    }
                }
                // A (finite) Range is a list of its values
                _ if arg.is_range() => {
                    for item in slurpy_elements(arg) {
                        add_item(&mut counts, &mut original_keys, &item);
                    }
                }
                _ => {
                    add_item(&mut counts, &mut original_keys, arg);
                }
            }
        }
        Ok(Value::bag_typed(counts, original_keys))
    }

    pub(super) fn builtin_mix(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        refuse_named_elements("mix", args)?;
        let args = self.reify_finite_closure_args(args)?;
        // Check for lazy inputs
        for arg in &args {
            if Self::is_lazy_for_coerce(arg) {
                return Err(RuntimeError::cannot_lazy_what("Mix"));
            }
        }
        // Elements become store keys below; resolve user `WHICH` first
        // (see `runtime::which_identity`).
        self.warm_which_identity_all(&args);
        let mut weights: HashMap<String, f64> = HashMap::new();
        let mut original_keys: ValueMap = ValueMap::default();

        let insert_value =
            |val: &Value, weights: &mut HashMap<String, f64>, original_keys: &mut ValueMap| {
                let (key, elem) = crate::runtime::utils::quanthash_elem_entry(val);
                crate::runtime::utils::record_quanthash_original(original_keys, &key, &elem);
                *weights.entry(key).or_insert(0.0) += 1.0;
            };

        for arg in &args {
            match arg.view() {
                // Itemized arrays ($[...]) are treated as a single element
                ValueView::Array(_, kind) if kind.is_itemized() => {
                    insert_value(arg, &mut weights, &mut original_keys);
                }
                // Regular arrays are flattened, nested lists included; each
                // element becomes a key
                ValueView::Array(..) => {
                    for item in slurpy_elements(arg) {
                        insert_value(&item, &mut weights, &mut original_keys);
                    }
                }
                // A bare hash is flattened into its pairs (each pair becomes a key);
                // an itemized one is a single element
                ValueView::Hash(_) if !arg.hash_is_itemized() => {
                    for pair in arg.hash_pairs().unwrap_or_default() {
                        insert_value(&pair, &mut weights, &mut original_keys);
                    }
                }
                // A Seq (e.g. from `.map`/`.comb`) is a list of elements, not one
                // opaque value — flatten it like a regular array.
                ValueView::Seq(_) | ValueView::HyperSeq(_) | ValueView::RaceSeq(_) => {
                    for item in slurpy_elements(arg) {
                        insert_value(&item, &mut weights, &mut original_keys);
                    }
                }
                // A (finite) Range is a list of its values
                _ if arg.is_range() => {
                    for item in slurpy_elements(arg) {
                        insert_value(&item, &mut weights, &mut original_keys);
                    }
                }
                _ => {
                    insert_value(arg, &mut weights, &mut original_keys);
                }
            }
        }
        Ok(Value::mix_with_original_keys(weights, original_keys))
    }

    /// VM-native dispatch for the pure list/coercion builtin *functions*
    /// (`val`/`list`/`slip`/`hash`/`item`) — collection constructors that reached the
    /// interpreter only via the generic `call_function` name-match fallback. They are
    /// pure / `&self` (no tree-walk, no mutable interpreter state beyond reading
    /// `self`), so the VM dispatches them straight to the existing `builtin_*` impls.
    /// Mirrors the `call_function` arms 1:1 — same args, same `self` => byte-identical.
    /// Dispatched after all user-sub resolution (so a user `sub list` still wins).
    pub(crate) fn try_native_collection_function(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let r = match name {
            "val" => self.builtin_val_routine(args),
            // `__mutsu_word_list` is the word-quoting literal's reserved
            // spelling (see `make_list_expr`): identical behaviour, but a name
            // a user's own `sub list` cannot shadow.
            "list" => self.builtin_list(args),
            "__mutsu_word_list" => Ok(Self::builtin_word_list(args)),
            "__mutsu_bare_slurpy" => Ok(Self::builtin_bare_slurpy(args)),
            "__mutsu_val_word_list" => Ok(Self::builtin_val_word_list(args)),
            // `Slip($x)` is `$x.Slip`, a coercion.
            "Slip" if args.len() == 1 && !args[0].is_nil() => return None,
            "slip" | "Slip" => self.builtin_slip(args),
            "hash" => self.builtin_hash(args),
            "item" => Ok(builtin_item(args)),
            "__object_hash" => self.builtin_object_hash(args),
            _ => return None,
        };
        Some(r)
    }


    // Cost: O(n), n = total number of nested items.
    pub(super) fn builtin_hash(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let mut flat_values = Vec::new();
        for arg in args {
            // A list object in a `$` is one key, filed under its text.
            let list = arg.list_subclass_storage().filter(|_| arg.instance_is_itemized());
            flat_values.extend(match list {
                Some(list) => vec![Self::itemize_value(list)],
                None if arg.is_quanthash() => vec![arg.clone()],
                None => Self::value_to_list(arg),
            });
        }
        // `hash(+@list)` flattens the plain Lists among the elements
        // (`hash((1, 2) Z (3, 4))`); itemized lists and Arrays stay whole.
        let mut items = Vec::with_capacity(flat_values.len());
        crate::runtime::methods_aggregate_ctor::extend_flatten_plain_lists(&mut items, flat_values);
        self.build_hash_from_items_warning(items)
    }

    /// `:{ ... }` — a `Mu`-keyed object hash. Builds like `hash(...)` (which
    /// records the key objects in `original_keys`), then tags the `Mu` key type
    /// and re-keys by `.WHICH`. Uses the warning-free builder: an object hash
    /// KEEPS a type-object key distinct (no ""-stringification warning).
    pub(super) fn builtin_object_hash(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let mut flat_values = Vec::new();
        for arg in args {
            flat_values.extend(Self::value_to_list(arg));
        }
        // A key object whose class declares `WHICH` is filed under that answer
        // (`:{ $a => 1 }` then `%h{$b} = 2` is one entry when they agree), so
        // the user's method runs before the pure keying layer asks for it.
        self.warm_which_identity_all(&flat_values);
        // An object hash is keyed by each key object's `.WHICH`, not by its
        // stringification.  Keeping that identity during construction matters
        // when two distinct objects have the same fallback `.Str`: stringifying
        // first would collapse them before `into_object_hash` can re-key them.
        let hash =
            crate::runtime::utils::build_hash_from_items_with_key_coercion(flat_values, None, |key| {
                Ok((crate::runtime::utils::value_which_key(key), true))
            })?;
        Ok(crate::runtime::utils::into_object_hash(hash, "Mu"))
    }

    pub(super) fn builtin_junction(
        &mut self,
        name: &str,
        mut args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let [only] = args.as_mut_slice() {
            let list = std::mem::replace(only, Value::NIL);
            *only = self.force_lazy_if_needed(list)?;
        }
        // Delegate to the single shared implementation in `builtins` (the same
        // one the VM-native dispatch uses) so this is no longer a duplicate
        // tree-walk copy. See `crate::builtins::functions::build_junction`.
        Ok(crate::builtins::build_junction(name, args))
    }

    /// `pair($key, $value)`, whose signature is `(Mu \key, Mu \value)`: the
    /// key is a value, the value keeps the container it was given.
    // Cost: O(a), a = arguments.
    pub(super) fn builtin_pair(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let named = |arg: &&Value| matches!(arg.view(), ValueView::Pair(..));
        let positional = args.iter().filter(|arg| !named(arg)).count();
        if positional != 2 {
            use super::types::arity_message::{too_few_positionals, too_many_positionals};
            let message = if positional < 2 {
                too_few_positionals(2, Some(2), positional)
            } else {
                too_many_positionals(2, 2, positional)
            };
            return Err(RuntimeError::new(message));
        }
        let [key, value] = args else {
            return Err(super::undefined_numeric::routine_no_match("pair", args));
        };
        // ADR-0021 I2: `pair(...)` is a data constructor, not argument-list
        // syntax — the result is a plain (positional-flavour) Pair.
        let key = super::types::unwrap_varref_value(key.clone())
            .deref_container()
            .deitemize_element();
        Ok(Value::value_pair(
            key,
            super::types::unwrap_varref_value(value.clone()),
        ))
    }

    pub(super) fn builtin_keys(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        self.builtin_unary_collection_method(args, "keys")
    }

    pub(super) fn builtin_values(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        self.builtin_unary_collection_method(args, "values")
    }

    pub(super) fn builtin_kv(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        self.builtin_unary_collection_method(args, "kv")
    }

    pub(super) fn builtin_pairs(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        self.builtin_unary_collection_method(args, "pairs")
    }

    // ADR-0019 Phase E box E11: route through the canonical resolver entry
    // point (`call_method_with_values`) instead of calling `native_method_0arg`
    // directly. The E2 catalog existence check
    // (`Interpreter::e2_native_method_exists`) stands in for the old
    // `Option`-based "did the native cascade recognize this name at all"
    // probe, preserving the exact fallback: an unrecognized `(target, method)`
    // pair (e.g. a bare `keys()` call, `target` defaulting to `Value::NIL`)
    // still yields an empty list rather than a dispatch error.
    fn builtin_unary_collection_method(
        &mut self,
        args: &[Value],
        method: &'static str,
    ) -> Result<Value, RuntimeError> {
        // (So that the call's site can take the method's row next time:
        // `vm_plain_builtin_call.rs`.)
        self.caches.native_arm_answered = Some(crate::symbol::Symbol::intern(method));
        let target = args.first().cloned().unwrap_or(Value::NIL);
        // `values($x)` of an object is `$x.list.values`.
        let object = target.deref_container();
        if let Some(answer) = self.try_any_list_view_method(&object, method, &[])? {
            return Ok(answer);
        }
        if self.e2_native_method_exists(&target, method) {
            self.call_method_with_values(target, method, Vec::new())
        } else {
            Ok(Value::array(Vec::new()))
        }
    }
}

/// The routine form of itemization. A list of arguments is one item.
// Cost: O(a), a = number of arguments for the multi-argument form.
pub(super) fn builtin_item(args: &[Value]) -> Value {
    match args {
        [value] => Value::item_of(value),
        // An empty argument list also produces an itemized List (#22282).
        _ => Value::array(args.to_vec()).item(),
    }
}
