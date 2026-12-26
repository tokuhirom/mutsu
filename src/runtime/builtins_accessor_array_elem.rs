//! `$obj.attr[i] = v` for the common shape, ahead of the general path
//! (`Interpreter::builtin_index_assign_method_lvalue`): the array twin of
//! `Interpreter::try_accessor_hash_elem_store_lane`.

use super::*;
use crate::value::{ArrayKind, ValueView};

/// Whether an element store keeps `value` as it is: a plain defined item, no
/// container, Proxy, aggregate or `Nil`.
// Cost: O(1).
pub(super) fn plain_element_value(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
            | ValueView::Enum { .. }
            | ValueView::Instance { .. }
            | ValueView::Version { .. }
    )
}

impl Interpreter {
    /// Store into an existing element of, or right after the last element of,
    /// the ordinary Array an instance's plain generated accessor answers: an
    /// `Int` index that is not negative, a plain item value, no method
    /// arguments and no bind. The value is checked against the attribute's
    /// declared element type; an Array that carries another element type, a
    /// native, shaped or role-composed one, and an element that is a bound
    /// container take the general path. So does a value that fails its check,
    /// whose error that path reports. `None` leaves `args` untouched for it.
    // Cost: O(1) amortized: one accessor-plan and one constraint memo lookup,
    // at most one type check, one slot write or append.
    pub(crate) fn try_accessor_array_elem_store_lane(
        &mut self,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let Some(crate::lvalue_call_values::ValueLvalueCall::IndexAssignMethod(call)) =
            crate::lvalue_call_values::classify_values(
                crate::lvalue_call::INDEX_ASSIGN_METHOD_POS,
                args,
            )
        else {
            return None;
        };
        if call.method_args.is_some() {
            return None;
        }
        let ValueView::Int(index) = call.index.unwrap_varref().deref_container().view() else {
            return None;
        };
        let index = usize::try_from(index).ok()?;
        // The arguments may still be as the call site pushed them: a
        // variable's `VarRef` or its scalar cell.
        let value = call.value.unwrap_varref().deref_container();
        if !plain_element_value(&value) {
            return None;
        }
        let target = &call.invocant.unwrap_varref().deref_container();
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        let ValueView::Str(method) = call.method.unwrap_varref().view() else {
            return None;
        };
        let method_sym = crate::symbol::Symbol::intern(&method);
        let elem_tc = self
            .accessor_elements_constraint(class_name, method_sym)?
            .filter(|tc| !matches!(tc.as_str(), "Mu" | "Any"));
        // A native element is converted to its size.
        if elem_tc
            .as_deref()
            .is_some_and(|tc| tc.starts_with(|c: char| c.is_ascii_lowercase()))
        {
            return None;
        }
        // Ahead of the lock below: a `subset`'s check runs user code.
        if let Some(tc) = elem_tc.as_deref()
            && !matches!(self.declared_type_accepts(tc, &value), Ok(true))
        {
            return None;
        }
        // As the general path: the invocant's attribute cell is the one
        // address every thread storing through this object agrees on.
        let attrs_addr = crate::gc::Gc::as_ptr(&attributes) as usize;
        let guard = crate::value::container_lock::ContainerStructGuard::acquire(attrs_addr);
        let current = match self.try_plain_accessor_value(target, method_sym)? {
            Ok(current) => current,
            Err(e) => return Some(Err(e)),
        };
        let ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray) = current.view()
        else {
            return None;
        };
        if items.composition.is_composed()
            || !crate::vm::vm_var_assign_element_fast_shared::element_slot_takes_plain_store(
                &items, index,
            )
        {
            return None;
        }
        if let Some(info) = self.types.container_type_metadata(&current) {
            let constraint = info.value_type.as_str();
            if !matches!(constraint, "" | "Mu" | "Any") && elem_tc.as_deref() != Some(constraint) {
                return None;
            }
        }
        // SAFETY: aliased in-place mutation of a shared container (see
        // `gc_contents_mut`), under the guard above; no borrow into the items
        // is live.
        let data = unsafe { crate::value::gc_contents_mut(&items) };
        let displaced = data.replace_element(index, value.clone());
        drop(guard);
        drop(displaced);
        Some(Ok(value))
    }
}
