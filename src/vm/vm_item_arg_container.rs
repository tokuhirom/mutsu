//! `OpCode::ItemArgContainer`: `$(EXPR)` as an argument is the item's own
//! container, so an `is rw` parameter takes it (#23360).

use super::*;
use crate::ast::ReadonlyKind;

impl Interpreter {
    /// See [`OpCode::ItemArgContainer`]. An item that can be iterated is its
    /// own container-less object in rakudo (`$[1, 2]`), and a read-only
    /// parameter's value has none either: both stay as they are, and the
    /// binder refuses them.
    // Cost: O(1).
    pub(super) fn exec_item_arg_container_op(
        &mut self,
        code: &CompiledCode,
        source: Option<(u32, u32)>,
    ) {
        if !self.item_arg_container().take() {
            return;
        }
        // The mark asked the call for a container; `.item` answers none.
        self.accessor_ref().set(false);
        let Some(item) = self.stack.last() else {
            return;
        };
        if item.is_container_ref() || item.is_proxy_value() || is_iterable_item(item) {
            return;
        }
        let item = item.descalarize().clone();
        let variables = source.and_then(|(name_idx, slot)| {
            match self.lexicals.readonly_kind_sym(code.const_sym(name_idx)) {
                Some(ReadonlyKind::Alias) => Some(item.clone()),
                Some(_) => None,
                None => {
                    let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
                    let slot = (slot != u32::MAX).then_some(slot);
                    self.capture_lvalue_invocant_cell(code, name, item.clone(), slot)
                }
            }
        });
        let container = variables.unwrap_or_else(|| {
            Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(item)))
        });
        self.stack.pop();
        self.stack.push(container);
    }
}

/// Whether `item` is of a type that does `Iterable`.
// Cost: O(1).
pub(crate) fn is_iterable_item(item: &Value) -> bool {
    let item = item.descalarize();
    item.is_range()
        || matches!(
            item.view(),
            ValueView::Array(..)
                | ValueView::Hash(..)
                | ValueView::Seq(..)
                | ValueView::Slip(..)
                | ValueView::LazyList(..)
        )
}
