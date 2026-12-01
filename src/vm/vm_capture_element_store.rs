//! Assignment to a captured positional or named argument.

use super::*;

impl Interpreter {
    /// A `|capture` element backed by the caller's cell writes through that
    /// cell (#12521). A captured bare value has no assignable container and
    /// raises `X::Assignment::RO` (#19726). Other lvalue forms keep the
    /// general subscript path.
    // Cost: O(1) for a positional element; O(1) expected for a named lookup.
    pub(super) fn try_capture_element_store(
        &mut self,
        place: StorePlace,
        var_name: &str,
        var_sym: Symbol,
        idx: &Value,
        is_positional: bool,
        val: &Value,
    ) -> Option<Result<(), RuntimeError>> {
        let target = self
            .place_get_sym(place, var_name, var_sym)?
            .deref_container();
        let ValueView::Capture { positional, named } = target.view() else {
            return None;
        };
        let elem = if is_positional {
            let i = crate::runtime::utils::to_int(idx);
            (i >= 0)
                .then_some(i as usize)
                .and_then(|i| positional.get(i))
        } else {
            named.get(&idx.to_string_value())
        }?;
        if elem.is_container_ref() {
            let mut slot = elem.clone();
            Value::assign_element_slot(&mut slot, val.clone());
            self.stack.push(val.clone());
            return Some(Ok(()));
        }
        // Proxies and entry paths have their own store machinery downstream.
        if elem.is_varref()
            || elem.is_proxy_value()
            || matches!(elem.view(), ValueView::HashEntryRef { .. })
        {
            return None;
        }
        Some(Err(RuntimeError::assignment_ro_value(
            elem.clone().deref_container(),
        )))
    }
}
