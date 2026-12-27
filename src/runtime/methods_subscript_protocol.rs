//! Value-level subscript protocol (`DELETE-KEY` / `DELETE-POS` / `EXISTS-POS`)
//! — the raku methods called on a container *value* rather than on a named
//! variable.
//!
//! mutsu implements `%h<k>:delete` / `@a[i]:delete` directly in the delete
//! opcode, which resolves its container by variable name, so the delete
//! protocol existed only on that name-keyed path (`vm_call_method_mut_ops`). A
//! container reached through anything else found no method at all — notably the
//! inner container of a `%h but R` mixin, which is what `:delete` on a mixin
//! dispatches through once a composed role supplies no protocol method itself.
//!
//! Both deletes here mutate the container *through its shared backing node*, so
//! every holder of the same container observes the change — including the
//! `Arc<Value>` a `Mixin` wraps, which no env-scanning writeback can reach.

use super::*;
use crate::symbol::Symbol;

/// raku's refusal message for removing anything from an immutable `Map`. It is
/// a plain `X::AdHoc`, as in Rakudo (`Map.new("a", 1).DELETE-KEY("a")` dies with
/// exactly this payload), not one of the typed assignment exceptions the
/// `Set`/`Bag`/`Mix` paths raise.
pub(crate) const MAP_REMOVAL_REFUSED: &str = "Can not remove values from a Map";

/// Refuse to remove an element of an immutable `Set`, `Bag` or `Mix`:
/// `Cannot modify an immutable Bag (Bag(a(2) b))` (X::Assignment::RO).
// Cost: O(1); O(n) for the gist of the refusal, n = elements.
pub(crate) fn refuse_quanthash_removal(container: &Value) -> Result<(), RuntimeError> {
    let name = match container.view() {
        ValueView::Mix(_, false) => "Mix",
        ValueView::Set(_, false) => "Set",
        ValueView::Bag(_, false) => "Bag",
        _ => return Ok(()),
    };
    let repr = crate::runtime::utils::gist_value(container);
    Err(RuntimeError::assignment_ro_typename(name, &repr))
}

/// Refuse a removal when `target` is an immutable `Map`.
///
/// raku refuses *every* removal from a Map, whatever route reaches it — the
/// `:delete` adverb, `.DELETE-KEY` on the value, a multidim slice — and refuses
/// it for a key the Map does not even hold. So every delete path calls this
/// before touching the container, rather than each deciding for itself.
pub(crate) fn refuse_map_removal(target: &Value) -> Result<(), RuntimeError> {
    if target.is_immutable_map() {
        return Err(RuntimeError::new(MAP_REMOVAL_REFUSED));
    }
    // A `Pair` DOES `Associative` — so a `<k>:delete` reaches it rather than
    // erroring as a non-container — but it is just as immutable as a `Map`, and
    // rakudo refuses with the same wording naming `Pair`
    // (`(c => True)<c>:delete`). Crane's `Crane.remove` reads exactly that
    // payload back out (`Can not remove values from a (\w+)`) to raise
    // `X::Crane::Remove::RO`; mutsu answered `Any` and removed nothing.
    if matches!(
        target.descalarize().view(),
        ValueView::Pair(..) | ValueView::ValuePair(..)
    ) {
        return Err(RuntimeError::new("Can not remove values from a Pair"));
    }
    Ok(())
}

impl crate::runtime::Interpreter {
    /// `Any.DELETE-POS($pos)` and `Any.DELETE-KEY($key)`, which every object
    /// that declares neither inherits: `Nil` for a type object, a `Failure` for
    /// a value; and of a type object `Any.AT-POS($pos)`, its own element 0
    /// where no variable holds it, `Any.AT-KEY($key)` and `Any.EXISTS-KEY($key)`,
    /// which has no keys. `None` for another call, and for an invocant that is no
    /// `Any`.
    // Cost: O(m), m = classes in the invocant's MRO, for those two methods only.
    pub(crate) fn any_element_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Value> {
        let what = match method {
            "DELETE-POS" => "elements",
            "DELETE-KEY" => "values",
            "AT-POS" | "AT-KEY" | "EXISTS-KEY"
                if matches!(target.view(), ValueView::Package(_)) =>
            {
                ""
            }
            _ => return None,
        };
        if args.iter().filter(|arg| !arg.is_string_pair_value()).count() != 1
            || !self
                .classhow_mro_unhidden_names(target)
                .iter()
                .any(|class| class == "Any")
        {
            return None;
        }
        if method == "AT-KEY" {
            return Some(Value::package(crate::symbol::wk::any()));
        }
        if method == "EXISTS-KEY" {
            return Some(Value::FALSE);
        }
        if method == "AT-POS" {
            return Some(match crate::runtime::to_int(&args[0]) {
                0 => target.clone(),
                pos => RuntimeError::out_of_range_failure("Index", Value::int(pos), "0..0"),
            });
        }
        if matches!(target.view(), ValueView::Package(_)) {
            return Some(Value::NIL);
        }
        Some(removal_refused_failure(what, target))
    }

    /// The element and store methods of `Any` that a call reached no row for:
    /// `STORE`, `ASSIGN-KEY` and the element methods with several indices. A
    /// value whose own type declares the method takes no such number of
    /// arguments (`%h.ASSIGN-KEY(1)`), which is `X::Multi::NoMatch`. `None`
    /// for another method and for an invocant that is no `Any`.
    // Cost: O(m) to decline, m = classes in the invocant's MRO, for those
    // methods only; else O(k) element reads, k = indices.
    pub(crate) fn any_store_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(
            method,
            "STORE"
                | "ASSIGN-POS"
                | "ASSIGN-KEY"
                | "AT-KEY"
                | "DELETE-POS"
                | "DELETE-KEY"
                | "EXISTS-KEY"
                | "AT-POS"
                | "EXISTS-POS"
                | "BIND-POS"
                | "BIND-KEY"
        ) || !self
            .classhow_mro_unhidden_names(target)
            .iter()
            .any(|class| class == "Any")
        {
            return None;
        }
        let positionals: Vec<&Value> = args
            .iter()
            .filter(|arg| !arg.is_string_pair_value())
            .collect();
        let no_candidate = || {
            crate::runtime::methods_signature_errors::builtin_multi_arity_mismatch(
                target, method, args,
            )
            .map(Err)
        };
        match method {
            // An empty List has no element to assign to.
            "STORE" if positionals.len() == 1
                && matches!(target.view(), ValueView::Array(items, kind)
                    if items.is_empty() && !kind.is_real_array()) =>
            {
                Some(Ok(target.clone()))
            }
            "STORE" => {
                if let Some(refused) = no_candidate() {
                    return Some(refused);
                }
                Some(Err(match target.view() {
                    ValueView::Nil => RuntimeError::assignment_ro_nil(),
                    ValueView::Package(name) => {
                        RuntimeError::assignment_ro_type_object(name.as_str())
                    }
                    _ => {
                        let gist = match self.call_method_with_values(
                            target.clone(),
                            "gist",
                            Vec::new(),
                        ) {
                            Ok(gist) => gist.to_string_value(),
                            Err(error) => return Some(Err(error)),
                        };
                        RuntimeError::assignment_ro_typename(&refused_class_name(target), &gist)
                    }
                }))
            }
            // The elements of a Range are in no container.
            "ASSIGN-POS" if positionals.len() == 2 => target
                .is_range()
                .then(|| Err(RuntimeError::assignment_ro_value(target.clone()))),
            // A value that is no list has the element 0 only.
            "ASSIGN-POS" if positionals.len() > 2 => {
                if !target.is_one_element_under_positional_subscript()
                    || matches!(target.view(), ValueView::Package(_) | ValueView::Nil)
                {
                    return None;
                }
                let (_, indices) = positionals.split_last()?;
                indices
                    .iter()
                    .map(|index| crate::runtime::to_int(index))
                    .find(|index| *index != 0)
                    .map(|index| {
                        Err(RuntimeError::out_of_range("Index", Value::int(index), "0..0"))
                    })
            }
            "ASSIGN-KEY" if positionals.len() == 2 => (!matches!(
                target.view(),
                ValueView::Package(_) | ValueView::Nil
            ))
            .then(|| {
                Err(RuntimeError::new(format!(
                    "Type {} does not support associative indexing.",
                    refused_class_name(target)
                )))
            }),
            "ASSIGN-KEY" => no_candidate(),
            // An enum has no shape of `Any`'s, whose rows these are.
            "AT-KEY" if positionals.len() == 1 && target.is_package_value() => {
                Some(Ok(Value::package(crate::symbol::wk::any())))
            }
            "EXISTS-KEY" if positionals.len() == 1 && target.is_package_value() => {
                Some(Ok(Value::FALSE))
            }
            // A type object autovivifies.
            "BIND-POS" | "BIND-KEY" if matches!(target.view(), ValueView::Package(_) | ValueView::Nil) => {
                None
            }
            "BIND-POS" => Some(Err(RuntimeError::bind_lhs())),
            "BIND-KEY" if positionals.len() == 2 => {
                Some(Err(RuntimeError::bind(&refused_class_name(target))))
            }
            "DELETE-KEY" | "EXISTS-KEY" if positionals.len() != 1 => no_candidate(),
            "AT-POS" | "EXISTS-POS" | "DELETE-POS" if positionals.len() > 1 => {
                if matches!(target.view(), ValueView::Package(_) | ValueView::Nil) {
                    return None;
                }
                let (first, rest) = positionals.split_first()?;
                let step =
                    match self.call_method_with_values(target.clone(), "AT-POS", vec![(*first).clone()])
                    {
                        // The element's container is read through.
                        Ok(step) => step.into_deref(),
                        Err(error) => return Some(Err(error)),
                    };
                if crate::runtime::types::is_failure_value(&step) {
                    if method != "AT-POS" {
                        step.mark_failure_handled();
                    }
                    return Some(Ok(match method {
                        "AT-POS" => step,
                        "EXISTS-POS" => Value::FALSE,
                        _ => removal_refused_failure("elements", &step),
                    }));
                }
                let rest = rest.iter().map(|index| (*index).clone()).collect();
                Some(self.call_method_with_values(step, method, rest))
            }
            _ => None,
        }
    }

    /// `Any`'s list methods on a built-in object that no row answers: they are
    /// `self.list.METHOD`, and the `list` of an object that is no list is the
    /// one item it is (`$*KERNEL.head`, `:($x).pairs`). `None` for any other
    /// method, a value that is no object, and an invocant that is no `Any`.
    // Cost: O(m) to decline, m = classes in the invocant's MRO, for those
    // methods only; else the method's cost on a list of one element.
    pub(crate) fn one_item_list_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(
            method,
            "list" | "head" | "tail" | "pairs" | "keys" | "kv" | "antipairs" | "Array" | "Slip"
                | "flat" | "pick" | "roll" | "batch" | "combinations" | "permutations" | "cache"
                | "end" | "minpairs" | "maxpairs" | "invert" | "pairup" | "reverse" | "Supply"
                | "eager" | "unique" | "repeated" | "squish" | "any" | "all" | "one" | "none"
                | "fmt" | "skip"
        ) || !matches!(
            target.view(),
            ValueView::Instance { .. }
                | ValueView::Whatever
                | ValueView::HyperWhatever
                | ValueView::Promise(_)
                | ValueView::Nil
        )
            || !(target.is_nil() || crate::runtime::types::value_is_defined(target))
            || !self
                .classhow_mro_unhidden_names(target)
                .iter()
                .any(|class| class == "Any")
        {
            return None;
        }
        // `Any.flat` and `Any.list` take no argument.
        if matches!(method, "flat" | "list") && args.iter().any(|arg| !arg.is_string_pair_value()) {
            return Some(Err(crate::runtime::methods_signature_errors::builtin_method_no_match(
                target, method, args,
            )));
        }
        let list = Value::array(vec![target.clone()]);
        if method == "list" {
            return Some(Ok(list));
        }
        Some(self.call_method_with_values(list, method, args.to_vec()))
    }
}

/// The type a subscript refusal names `target` by: a `List` is named `List`,
/// not `Array`, and a typed container with its parameter.
// Cost: O(1) plus the length of the type's name.
pub(crate) fn refused_class_name(target: &Value) -> String {
    if let Some(name) = crate::runtime::utils::message_container_name(target) {
        return name;
    }
    match target.view() {
        ValueView::Array(..) => crate::value::type_name::value_type_name(target).to_string(),
        _ => crate::value::types::what_type_name(target),
    }
}

/// The `Failure` rakudo's `Any` answers for a removal from `target`.
// Cost: O(1) plus the length of the type's name.
pub(crate) fn removal_refused_failure(what: &str, target: &Value) -> Value {
    let class = refused_class_name(target);
    RuntimeError::adhoc_failure(&format!(
        "Can not remove {what} from a {}",
        crate::value::user_facing_type_name(&class)
    ))
}

/// Rakudo's refusal of `$map.ASSIGN-KEY($key, ...)` and `$map{$key} = ...` on an
/// immutable `Map`: it names whether the key would have been added or changed.
/// A slice (`%map<a b> = 1, 2`) fails at its first key.
// Cost: O(k) expected, k = key string length.
pub(crate) fn refuse_map_assignment(map: &Value, key: &Value) -> RuntimeError {
    refuse_map_assignment_of("Map", map, key)
}

/// [`refuse_map_assignment`] for `map`, the storage of an object of `type_name`.
// Cost: as `refuse_map_assignment`.
pub(crate) fn refuse_map_assignment_of(type_name: &str, map: &Value, key: &Value) -> RuntimeError {
    let key = match key.view() {
        ValueView::Array(keys, kind) if !kind.is_itemized() && !keys.items().is_empty() => {
            keys.items()[0].to_string_value()
        }
        _ => key.to_string_value(),
    };
    let held = match map.view() {
        ValueView::Hash(data) => data.get(&key).map(Value::deref_container),
        _ => None,
    };
    let (verb, prep) = match held {
        Some(_) => ("change", "in"),
        None => ("add", "to"),
    };
    RuntimeError::new(format!("Cannot {verb} key '{key}' {prep} an immutable {type_name}"))
        .refusing(held.unwrap_or(Value::NIL))
}

impl Interpreter {
    /// `%h.DELETE-KEY($key)` on a hash value: remove the entry and return the
    /// value it held, or the hash's `is default(...)` value (else its element
    /// type object) when the key was absent.
    // Cost: O(T + k) expected, T = key type check/coercion, k = key string length.
    pub(crate) fn hash_delete_key_value(
        &mut self,
        target: &Value,
        key_arg: &Value,
    ) -> Result<Value, RuntimeError> {
        let prepared = self.prepare_hash_key_arg(target, key_arg.clone())?;
        let key_arg = &prepared;
        refuse_map_removal(target)?;
        let ValueView::Hash(map) = target.view() else {
            return Ok(Value::NIL);
        };
        // An object hash stores `.WHICH` keys; a plain hash the stringified key.
        let key = if map.key_type.is_some() {
            crate::runtime::utils::value_which_key(key_arg)
        } else {
            key_arg.to_string_value()
        };
        let old = if map.contains_key(&key) {
            self.resolve_hash_entry(&map, &key)
        } else {
            map.default.as_deref().cloned().unwrap_or_else(|| {
                Value::package(Symbol::intern(map.value_type.as_deref().unwrap_or("Any")))
            })
        };
        let mut container = target.clone();
        container.with_hash_mut(|gc| {
            let data = crate::value::gc_data_mut(gc);
            data.remove(&key);
            if let Some(original) = data.original_keys.as_mut() {
                original.remove(&key);
            }
        });
        Ok(old)
    }

    /// `@a.DELETE-POS($index)` on an array value: leave a hole at `$index` and
    /// return what it held. Trailing holes are then trimmed, so deleting the
    /// last element shortens the array (`[1,2,3].DELETE-POS(2)` leaves
    /// `[1, 2]`) — the same trimming the `:delete` opcode performs. An
    /// explicitly-assigned type object is not a hole, so `[1, 2, Any]` keeps
    /// its length, matching raku.
    pub(crate) fn array_delete_pos_value(&mut self, target: &Value, index: usize) -> Value {
        let mut container = target.clone();
        let deleted = container.with_array_mut(|gc, kind| {
            let shaped = kind.is_shaped();
            delete_pos_in_array_data(crate::value::gc_data_mut(gc), index, shaped)
        });
        deleted.unwrap_or(Value::NIL)
    }

}

/// `.DELETE-POS` of `index` on one array level, in place: the slot becomes
/// a hole and trailing holes are trimmed, so deleting the last element
/// shrinks the array. Shared by the single- and multi-dimension forms
/// (`multidim_delete_pos` reaches the innermost level and calls this).
/// Returns the deleted element's value, or the element type object past the end.
// Cost: O(t), t = trailing holes trimmed.
pub(crate) fn delete_pos_in_array_data(
    data: &mut crate::value::ArrayData,
    index: usize,
    shaped: bool,
) -> Value {
    if index >= data.items().len() {
        // Past the end answers what a hole reads: the element type object
        // (`Any`, `Int` for `my Int @a`), as rakudo's `DELETE-POS` does.
        return crate::runtime::Interpreter::native_fill_for_constraint(data.value_type.as_deref());
    }
    // ADR-0049 slice 5: the vacated slot gets the standard
    // `Package("Any")` gap marker, not a raw `Value::NIL` -- `Nil` is
    // no longer a hole sentinel, only `ArrayData::initialized` (which
    // is already correctly cleared for `index` below) is. The RETURN
    // value (the element's old content, handed back to the caller as
    // `.DELETE-POS`'s result) is unaffected -- only the slot left
    // behind changes.
    let gap_marker = crate::runtime::Interpreter::native_fill_for_constraint(data.value_type.as_deref());
    let old_len = data.items().len();
    let old = data.replace_elem_raw(index, gap_marker);
    // Materialize the "all present" range (`None` means every
    // in-range index exists) before removing `index`, so a
    // previously bulk-constructed array (`initialized == None`)
    // correctly records the vacated slot as a hole instead of the
    // removal being a silent no-op on a nonexistent set.
    data.initialized
        .get_or_insert_with(|| (0..old_len).collect())
        .remove(&index);
    // A shaped array is fixed-size: the slot becomes a hole but the
    // array keeps every slot, as the `:delete` op does (#10925).
    if !shaped {
        data.trim_trailing_holes();
    }
    match old.view() {
        ValueView::Scalar(inner) => inner.clone(),
        ValueView::ContainerRef(cell) => cell.load(),
        _ => old.clone(),
    }
}
