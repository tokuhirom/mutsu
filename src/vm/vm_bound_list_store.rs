//! `List.STORE`: a whole-value assignment to an `@` name bound to something
//! that is not an `Array`.
//!
//! `my @q := (1, 2)` binds the List itself, so `@q = 4` is not a replacement of
//! the variable's value: rakudo calls `List.STORE`, which assigns into each
//! element. An element that is a container takes one value (`Nil`, that is the
//! container's default, once the values run out), an `Array` or a `Hash`
//! takes all the values that are left, a nested `List` stores on into its own
//! elements, and any other element has nothing to assign into, so the
//! assignment dies naming it. A `Range` or a
//! `Blob` has no container at all and is named whole. The same rule covers a
//! routine's `@p` parameter, a bound slice (`my @s := @a[1, 2]`) and a List
//! literal's own elements (`f() = 1, 2`).

use super::*;

/// Whether the value an `@` name holds is stored *into* (or refused) by a
/// whole-value assignment instead of being replaced: a `List`, a `Range` or a
/// `Blob` the name was bound to, directly or through a shared cell.
// Cost: O(d), d = binding cells in front of the value (0 or 1 in practice).
pub(crate) fn is_bound_positional_store_target(holder: &Value) -> bool {
    if holder.is_container_ref() {
        return is_bound_positional_store_target(&holder.deref_container());
    }
    match holder.view() {
        ValueView::Array(_, kind) => kind.is_immutable_list(),
        ValueView::Slip(_) => true,
        // A `.List` view that is still to be read.
        ValueView::Seq(body) => matches!(
            body.view(),
            crate::value::SeqView::List | crate::value::SeqView::ItemList
        ),
        ValueView::Instance { class_name, .. } => {
            crate::value::buf_class_names::is_buf_or_blob_class(class_name.as_str())
        }
        _ => holder.is_range(),
    }
}

impl Interpreter {
    /// The value the `@` variable or attribute `name` holds, when a whole-value
    /// assignment stores into it ([`is_bound_positional_store_target`]). A
    /// package-qualified name is assigned through its stash entry, which the
    /// store replaces (`@M::o = 4`).
    ///
    /// A name `code` has no slot for can be a variable of the running
    /// routine's own unit, which the env does not hold: the `@l` of a module's
    /// `my @l is List`, or the `%m` of its `my %m is Map`, which refuses the
    /// store too.
    // Cost: O(1): one env probe, plus an attribute lookup for `@!a` / `@.a`
    // and the unit lexical's for a free name.
    pub(crate) fn bound_positional_store_holder(
        &self,
        code: &CompiledCode,
        name: &str,
        sym: Symbol,
    ) -> Option<Value> {
        let unit_lexical = || {
            (code.local_slots_of(sym).is_empty() && !crate::qualified::is_qualified(sym))
                .then(|| self.unit_lexical_slot(name, Some(sym)))
                .flatten()
        };
        if name.starts_with('%') {
            let held = unit_lexical()?.into_deref();
            return held.is_immutable_map().then_some(held);
        }
        let rest = name.strip_prefix('@')?;
        if crate::qualified::is_qualified(sym) {
            return None;
        }
        let held = if rest.starts_with(['!', '.']) {
            self.read_self_attr_cell(name)
        } else {
            None
        };
        let held = match held {
            Some(held) => held,
            None => match unit_lexical() {
                Some(held) => held,
                None => self.env().get_sym(sym)?.clone(),
            },
        };
        is_bound_positional_store_target(&held).then(|| held.into_deref())
    }

    /// Whether the value the readonly `@` or `%` name `name` holds, not the mark,
    /// decides a whole-value assignment. `constant @c = 1, 2` and `my @l is
    /// List` are marked as names of an immutable value, but a List refuses the
    /// store by naming its element, and `constant @c = [1, 2]` holds an Array
    /// that takes it.
    // Cost: O(1) (one readonly-set probe, plus an env probe for a marked name).
    pub(crate) fn whole_store_decided_by_value(&self, name: &str, sym: Symbol) -> bool {
        name.starts_with(['@', '%'])
            && self.lexicals.readonly_kind_sym(sym)
                == Some(crate::ast::ReadonlyKind::ImmutableValue)
            && self.env().get_sym(sym).is_some_and(|held| {
                (name.starts_with('@') && is_bound_positional_store_target(held))
                    || Self::is_sigilless_assignable_aggregate(&held.deref_container())
            })
    }

    /// The readonly check of a whole-value assignment to `name`.
    // Cost: O(1) (see [`Self::whole_store_decided_by_value`]).
    pub(crate) fn check_whole_store_readonly(
        &self,
        name: &str,
        sym: Symbol,
    ) -> Result<(), RuntimeError> {
        if self.whole_store_decided_by_value(name, sym) {
            return Ok(());
        }
        self.check_readonly_for_modify_sym(name, sym)
    }

    /// Assign `rhs` to the List, Range or Blob an `@` name is bound to (see
    /// [`is_bound_positional_store_target`]).
    // Cost: O(n + m), n = the List's elements, m = the RHS's elements; a
    // refusal renders the refused value.
    pub(crate) fn store_into_bound_positional(
        &mut self,
        holder: &Value,
        rhs: &Value,
    ) -> Result<(), RuntimeError> {
        let target = holder.deref_container();
        if let ValueView::Instance { class_name, .. } = target.view()
            && !crate::runtime::utils::is_blob_like_class(class_name.as_str())
        {
            return self.buf_store(&target, rhs);
        }
        self.reify_unread_lists(&target)?;
        if !matches!(
            target.view(),
            ValueView::Array(..) | ValueView::Slip(_) | ValueView::Seq(_)
        ) {
            return Err(self.assignment_ro_error_for(target));
        }
        // The values are read before the first store: `@q = $b, $a` over
        // `@q := ($a, $b)` swaps the two.
        let values: Vec<Value> = self
            .assignment_rhs_values(rhs)?
            .into_iter()
            .map(|value| {
                let value = value.into_deref();
                // An element that does not exist yet: what it reads as, not
                // the element (`(at(@a, 0), $x) = %h<z>, 5`).
                match value.view() {
                    ValueView::HashEntryRef { .. } => value.hash_entry_read(),
                    _ => value,
                }
            })
            .collect();
        self.store_values_into_list(&target, &mut values.into_iter())
    }

    /// Store `values` into the elements of the List `list`.
    // Cost: O(n + m), n = the elements of `list` and of the Lists nested in it,
    // m = `values`.
    fn store_values_into_list(
        &mut self,
        list: &Value,
        values: &mut std::vec::IntoIter<Value>,
    ) -> Result<(), RuntimeError> {
        let elements: Vec<Value> = match list.view() {
            ValueView::Array(items, ..) => items.iter().cloned().collect(),
            ValueView::Slip(items) => items.iter().cloned().collect(),
            ValueView::Seq(body) => body.iter().cloned().collect(),
            _ => return Ok(()),
        };
        for (i, element) in elements.into_iter().enumerate() {
            match element.view() {
                ValueView::ContainerRef(cell) => {
                    if cell.is_readonly() {
                        return Err(self.assignment_ro_error_for(cell.load()));
                    }
                    let value = values.next().unwrap_or(Value::NIL);
                    let value = self.element_store_through_cell(&cell, value)?;
                    Value::store_through_cell(&cell, &value);
                }
                ValueView::HashEntryRef { .. } => {
                    // The deferred entry is created by its first write, and the
                    // List then holds the entry's cell.
                    let value = values.next().unwrap_or(Value::NIL);
                    let cell = self.store_into_missing_element(&element, value)?;
                    list.array_set_in_place(i, Value::container_ref(cell));
                }
                ValueView::Proxy { .. } => {
                    let value = values.next().unwrap_or(Value::NIL);
                    if let Some(stored) = self.assign_lvalue_container(&element, value) {
                        stored?;
                    }
                }
                ValueView::Array(_, ArrayKind::List) => {
                    self.store_values_into_list(&element, values)?;
                }
                _ => {
                    // A bare itemized aggregate (`($[1],)`) is a Scalar's
                    // content without the Scalar.
                    if element.hash_is_itemized()
                        || matches!(element.view(), ValueView::Array(_, kind) if kind.is_itemized())
                    {
                        return Err(RuntimeError::readonly_variable());
                    }
                    let rest = Value::array(values.collect());
                    if self.store_into_aggregate_lvalue(&element, rest)?.is_none() {
                        return Err(self.assignment_ro_error_for(element));
                    }
                }
            }
        }
        Ok(())
    }
}
