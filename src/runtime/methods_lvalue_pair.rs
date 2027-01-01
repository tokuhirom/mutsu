//! `Pair.value = $v` (ADR-11276 §9.240): the lvalue row of `Pair.value`,
//! which assigns through whatever container stands behind the pair's value.

use super::*;
use crate::builtins::method_table::LvalueCall;

impl Interpreter {
    /// `Pair.value = $v`: `None` for a receiver that is no pair.
    // Cost: O(1) for a cell or a hash entry; O(n) to replace an Array/Hash
    // value's contents, n = elements assigned.
    pub(crate) fn lvalue_pair_value(
        &mut self,
        call: &LvalueCall<'_>,
    ) -> Option<Result<Value, RuntimeError>> {
        self.assign_pair_value(call.target, call.value.clone())
            .transpose()
    }

    fn assign_pair_value(
        &mut self,
        target: &Value,
        value: Value,
    ) -> Result<Option<Value>, RuntimeError> {
        // The lvalue builtin receives its target as a VarRef when the
        // source Pair was named (`$p.value = ...`); inspect the carried
        // Pair rather than the call-bound wrapper.
        let pair_target = target.unwrap_varref();
        let pair_data = match pair_target.view() {
            ValueView::Pair(key, current_value) => Some((
                key.clone(),
                Value::str(key.clone()),
                Box::new(current_value.clone()),
            )),
            ValueView::ValuePair(key, current_value) => Some((
                key.to_string_value(),
                (*key).clone(),
                Box::new(current_value.clone()),
            )),
            _ => None,
        };
        if let Some((_key, key_elem, mut current_value)) = pair_data {
            // `<a> Z=> (%h<x>,)`: a list holds the token of a missing element in
            // a cell.
            if current_value.names_missing_element() {
                *current_value = current_value.deref_clone();
            }
            // A Pair emitted by a mutable QuantHash's `.pairs` carries the
            // container that holds the QuantHash. Unlike an Array/Hash
            // element, the weight cannot be a ContainerRef: assigning zero
            // removes the key. This is intentionally attached to the Pair
            // rather than `topic_source_var`, so storing the Pair or using an
            // explicit loop parameter keeps the write alive. The updated
            // QuantHash is stored into that container, which the variable
            // itself holds, so nothing is written back by name (ADR-19693).
            if let Some(source) = pair_target.quanthash_weight_source() {
                let value = self.settle_weight(&source.deref_container(), value)?;
                Self::quanthash_set_weight_in_cell(&source, &key_elem, &value)?;
                return Ok(Some(value));
            }
            // `a => $buf[0]`: the value is the element's own reference, whose
            // STORE writes the element (#23213).
            // So it is of an element bound to a Proxy (`%h<a> := $proxy`).
            let held = match current_value.as_ref().view() {
                ValueView::HashEntryRef { .. } => current_value.hash_entry_read(),
                _ => current_value.deref_container(),
            };
            if held.is_proxy_value() {
                return self.assign_proxy_lvalue(held, value).map(Some);
            }
            // A Pair whose value is a live `HashEntryRef` (a `for %h -> $p`
            // loop pair) writes `.value` straight through to the shared hash
            // node in place, so `$p.value = X` updates `%h{$p.key}` and the
            // ref keeps reading the new value.
            if let ValueView::HashEntryRef { eager, .. } = current_value.as_ref().view()
                && let Some(terminal) = current_value.hash_entry_terminal()
            {
                // A DEFERRED token (`k => %h<x>`, `k => @a[5]` for a slot
                // that does not exist yet) only reads through a
                // `ContainerRef` cell, so the first write materializes the
                // slot as one: the Pair then sees its own write.
                let has_cell = matches!(
                    terminal.peek().as_ref().map(Value::view),
                    Some(ValueView::ContainerRef(_))
                );
                let value = Self::itemize_scalar_store_value(value);
                if eager || has_cell {
                    terminal.insert(value.clone());
                } else {
                    self.materialize_entry_cell(&terminal, value.clone())?;
                }
                return Ok(Some(value));
            }
            // A Pair whose value is a shared `ContainerRef` (built by `key =>
            // $var`) aliases the source variable's container. Writing `.value`
            // updates the cell in place, so `$pair.value = X` writes through to
            // `$var` (S02:1704). The type constraint, if any, is enforced by
            // the cell itself on assignment.
            if let ValueView::ContainerRef(cell) = current_value.as_ref().view() {
                // A frozen Pair value (after `.freeze`) is read-only: any
                // assignment raises X::Assignment::RO (Pair.rakudoc).
                if crate::value::is_container_frozen(&cell) {
                    let guard = cell.lock().unwrap();
                    let type_name = crate::value::what_type_name(&guard);
                    let repr = guard.to_string_value();
                    return Err(RuntimeError::assignment_ro_typename(&type_name, &repr));
                }
                // The entry of a `*%h` for an element that does not exist yet
                // (`f(k => %g<x>)`): the first store makes the element.
                if let Some(terminal) = Self::value_cell_of(&cell).load().hash_entry_terminal() {
                    let item = Self::itemize_scalar_store_value(value);
                    if !self.materialize_entry_in_cell(&cell, &terminal, item.clone())? {
                        // Something else has made it since.
                        terminal.insert(item.clone());
                    }
                    return Ok(Some(item));
                }
                // An `@`/`%` variable's own cell takes the list; a scalar one
                // holds it as one item, and resets on a `Nil`.
                let aggregate = cell.load().with_deref(|held| match held.view() {
                    ValueView::Array(_, kind) => !kind.is_itemized(),
                    ValueView::Hash(_) => !held.hash_is_itemized(),
                    _ => false,
                });
                // Checks a typed container's `of`-type constraint, so
                // `Pair.new("foo", my Int $).value = "bar"` raises
                // X::TypeCheck::Assignment (S02-types/pair.t).
                let stored = if aggregate {
                    self.coerce_container_cell_store(&cell, value)?
                } else {
                    let item = self.element_store_through_cell(&cell, value)?;
                    Self::itemize_scalar_store_value(item)
                };
                cell.store(stored.clone());
                return Ok(Some(stored));
            }
            // `.value = X` / `.value--` on a Pair yielded by a mutable
            // QuantHash's `.pairs` (`for $b.pairs { .value = 42 }`,
            // `$b` a BagHash/MixHash/SetHash) writes the new weight back to
            // the source container. `topic_source_var` names that container
            // (set by the for-loop). Weight 0 removes the key; a non-numeric
            // Str coercion raises X::Str::Numeric. An immutable Bag/Mix/Set
            // falls through to the read-only guard below.
            if let Some(source) = self.topic_state.topic_source_var.clone()
                && matches!(
                    self.env
                        .get(&source)
                        .map(Value::deref_container)
                        .as_ref()
                        .map(Value::view),
                    Some(
                        ValueView::Bag(_, true)
                            | ValueView::Mix(_, true)
                            | ValueView::Set(_, true)
                    )
                )
            {
                self.quanthash_set_weight_elem(&source, &key_elem, &value)?;
                return Ok(Some(value));
            }
            // A reference-valued Pair *binds* its value — rakudo's `Pair`
            // BUILD does `$!value := value`, so the pair holds the
            // Array/Hash container itself and `.value = X` assigns INTO
            // that container rather than rebinding the pair:
            // `my @a = 1,2; my $p = (a => @a); $p.value = (3,4)` leaves
            // `@a` as `[3 4]`. mutsu already shares the `Gc` here (a
            // `$p.value.push` writes through), so replacing the contents in
            // place reaches every alias. An immutable `List`/`ItemList`
            // value is not assignable: raku list-assigns into it and dies on
            // the first element (`(a => (1,2))`), or does nothing at all
            // when it is empty (`(a => ())`).
            match current_value.as_ref().view() {
                ValueView::Array(_, kind) if crate::runtime::methods_mut_method_lvalue::array_kind_is_mutable(kind) => {
                    if let Some(stored) =
                        self.store_into_aggregate_lvalue(&current_value, value.clone())?
                    {
                        return Ok(Some(stored));
                    }
                }
                ValueView::Array(list_items, _) => {
                    let Some(first) = list_items.first().cloned() else {
                        return Ok(Some(value));
                    };
                    let type_name = crate::value::what_type_name(&first);
                    return Err(RuntimeError::assignment_ro_typename(
                        &type_name,
                        &first.to_string_value(),
                    ));
                }
                ValueView::Hash(map) if map.declared_type.as_deref() != Some("Map") => {
                    if let Some(stored) =
                        self.store_into_aggregate_lvalue(&current_value, value.clone())?
                    {
                        return Ok(Some(stored));
                    }
                }
                _ => {}
            }

            // Everything that could put a container behind the pair value
            // has now been tried: a `ContainerRef` wrote through its cell
            // above (ADR-0036 — every element producer hands out the
            // element's container, so a pair derived from an array or hash
            // element arrives here already carrying that cell), a live
            // `HashEntryRef` wrote through its node, a mutable QuantHash
            // weight went through `topic_source_var`, and a reference value
            // was assigned into just now. What is left is a pair holding a
            // *bare* value, and raku's `rw` `Pair.value` accessor has
            // nothing to assign into: `my $p = (1 => "a"); $p.value = "z"`
            // dies with "Cannot modify an immutable Str (a)".
            let type_name = crate::value::what_type_name(current_value.as_ref());
            return Err(RuntimeError::assignment_ro_typename(
                &type_name,
                &current_value.to_string_value(),
            ));
        }
        Ok(None)
    }
}
