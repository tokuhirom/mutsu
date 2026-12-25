//! `$x[*-1]`, `$x[0, *-1]` and `$x[*]` for an `$x` that does not do
//! `Positional`.
//!
//! Rakudo reads such a value as a list of one item, itself (`Any.AT-POS`), but
//! calls the code of a subscript with the value's own `.elems`: `%h[*-1]` of a
//! one-key hash is the hash, of a two-key hash it is out of range. The plain
//! integer reads are arms of `exec_index_op_with_positional`; this file turns
//! a subscript that needs the element count into them.
use super::vm_range_subscript::{check_computed_positions, slice_position};
use super::vm_var_index_ops::{
    index_needs_target_elems, make_scalar_effective_index_failure, one_element_positional_read,
};
use super::*;

/// What a positional store into a value that is one item addresses.
pub(super) enum OneItemStore {
    /// `$x[0]`, `$x[*-1]`: the item.
    Item,
    /// `$x[0, 1]`, `$x[*]`: a slice of so many places.
    Slice(usize),
}

impl Interpreter {
    /// What `target[index] = v` stores into, for a `target` that is one item.
    /// Any place but the first is out of range.
    // Cost: O(1) for an `Int`; else `.elems` and one call per code index, plus
    // O(k), k = indices.
    pub(super) fn one_item_store_target(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Result<OneItemStore, RuntimeError> {
        let out_of_range = |what: &str, at: i64| {
            Err(RuntimeError::out_of_range_named(
                what,
                Value::int(at),
                "0..0",
            ))
        };
        let (position, what) = match index.view() {
            ValueView::Whatever => return Ok(OneItemStore::Slice(1)),
            ValueView::Sub(code) => {
                let elems = match target.view() {
                    ValueView::Hash(items) => items.len() as i64,
                    _ => self.subscripted_elems(target),
                };
                (self.one_item_position(&code, elems)?, "Effective index")
            }
            _ => (index.clone(), "Index"),
        };
        if position.is_range() || position.as_list_items().is_some() {
            let places = crate::vm::vm_var_assign_index_named::finite_int_range_as_list(&position)
                .unwrap_or(position);
            return Ok(OneItemStore::Slice(
                crate::runtime::utils::value_to_list(&places).len(),
            ));
        }
        match slice_position(&position).unwrap_or_else(|| crate::runtime::to_int(&position)) {
            0 => Ok(OneItemStore::Item),
            at => out_of_range(what, at),
        }
    }

    /// The value of `target[index]` when `target` is one item and `index`
    /// needs its element count; `None` sends the read down the general path.
    // Cost: O(1) when the index holds no code and is no `*`; else `.elems`,
    // plus O(k) and one call per code index, k = indices.
    pub(super) fn one_item_computed_subscript(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        // `IO::Path::Parts` is a `Positional` that counts as one element.
        if matches!(target.view(), ValueView::Instance { class_name, .. }
                if class_name == crate::sym!("IO::Path::Parts"))
            && let ValueView::Sub(code) = index.view()
        {
            let elems = self.subscripted_elems(target);
            let position = self.one_item_position(&code, elems)?;
            if matches!(position.view(), ValueView::Int(at) if !(0..3).contains(&at)) {
                return Ok(Some(Value::NIL));
            }
            return self
                .try_compiled_method_or_interpret(target.clone(), "AT-POS", vec![position])
                .map(Some);
        }
        if matches!(index.view(), ValueView::Whatever) {
            // `%h[*]` lists the pairs, which is the general path's answer.
            return Ok(self
                .instance_is_one_item(target)
                .then(|| Value::array(vec![target.clone()])));
        }
        if !index_needs_target_elems(index)
            || matches!(index.view(), ValueView::Array(_, ArrayKind::ItemList))
            || !(target.is_one_element_under_positional_subscript()
                || self.instance_is_one_item(target))
        {
            return Ok(None);
        }
        let elems = match target.view() {
            ValueView::Hash(items) => items.len() as i64,
            _ => self.subscripted_elems(target),
        };
        if let ValueView::Array(indices, _) = index.view() {
            let indices: Vec<Value> = indices.iter().cloned().collect();
            let mut positions = Vec::with_capacity(indices.len());
            for item in indices {
                positions.push(match item.view() {
                    ValueView::Sub(code) => self.one_item_position(&code, elems)?,
                    _ => item,
                });
            }
            return Ok(Some(one_element_positional_read(
                target,
                &Value::array(positions),
            )));
        }
        let ValueView::Sub(code) = index.view() else {
            return Ok(None);
        };
        let position = self.one_item_position(&code, elems)?;
        Ok(Some(match position.view() {
            ValueView::Int(i) if i != 0 => make_scalar_effective_index_failure(i),
            _ => one_element_positional_read(target, &position),
        }))
    }

    /// What the code of a subscript answers for `elems` elements: an `Int`
    /// position, or a list of them.
    // Cost: one call, plus O(p), p = positions of a range or a list.
    fn one_item_position(
        &mut self,
        code: &crate::gc::Gc<crate::value::SubData>,
        elems: i64,
    ) -> Result<Value, RuntimeError> {
        let position = self.call_subscript_code_checked(code, elems)?;
        crate::vm::vm_var_ops::throw_if_failure(&position)?;
        if position.is_range() || position.as_list_items().is_some() {
            check_computed_positions(&position)?;
            return Ok(
                crate::vm::vm_var_assign_index_named::finite_int_range_as_list(&position)
                    .unwrap_or(position),
            );
        }
        Ok(slice_position(&position).map_or(position, Value::int))
    }

    /// Whether `target` is an object whose `[...]` is `Any`'s: no positional
    /// storage, no `AT-POS` of its own, and no `Positional` role.
    // Cost: O(m), m = classes and roles of the instance's type.
    pub(crate) fn instance_is_one_item(&mut self, target: &Value) -> bool {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return false;
        };
        let class = class_name.as_str();
        !(attributes.contains_key(crate::symbol::wk::array_storage())
            || attributes.contains_key("list")
            || target.is_match_instance()
            || crate::runtime::utils::is_native_elems_class(class)
            || self.class_has_native_at_pos(class_name)
            || self.has_user_method_including_role(class, "AT-POS")
            || self.type_matches_value("Positional", target)
            || (!self.types.has_class(class) && self.type_matches_value("Iterable", target))
            || self.is_iterator_sequence_instance(target))
    }
    /// Whether `class` or a class it inherits from, other than `Any`, has an
    /// `AT-POS` row of its own (`Backtrace`, `Uni`, `IO::Path::Parts`, ...).
    // Cost: O(c), c = classes in the MRO.
    fn class_has_native_at_pos(&self, class: Symbol) -> bool {
        self.types
            .mro_syms_readonly(class.as_str())
            .iter()
            .chain(std::iter::once(&class))
            .take_while(|owner| **owner != crate::symbol::wk::any())
            .any(|owner| {
                crate::builtins::method_table::owner_row(*owner, crate::sym!("AT-POS"), 1).is_some()
            })
    }
}
