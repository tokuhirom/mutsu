//! The reading `nqp::` ops a type-dispatching encoder runs per value:
//! `nqp::atpos` and `nqp::decont`. One implementation each, shared by the
//! dispatch table's arms (`nqp_ops_builtin.rs`) and TRIR's typed forms
//! (`TrOp::AtPosO`, `TrOp::DecontO`; ADR-20992 Part A).

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// `nqp::decont($x)`: strip the container off a value. Raku's `.item` twin at
/// the nqp level. An aliasing element cell (`%h.values[0]`, a `.pairs` value)
/// is a container too: the result is the object it holds, so
/// `nqp::decont(.value) =:= SENTINEL` compares objects (#18812). So is the
/// item mark a `$` variable leaves on an aggregate: `nqp::decont($list)` is the
/// List, which fills an array.
// Cost: O(1).
pub(crate) fn nqp_decont(v: Value) -> Value {
    let v = crate::runtime::types::unwrap_varref_value(v).deref_container();
    if v.is_scalar_leaf() || v.is_lazy_match_value() {
        return v;
    }
    v.deitemize_element()
}

impl Interpreter {
    /// `nqp::atpos(list, idx)`.
    // Cost: O(1) (an IterationBuffer target's attribute lookup is a hash probe).
    pub(crate) fn nqp_atpos(&mut self, list: &Value, idx: i64) -> Result<Value, RuntimeError> {
        if let Some(attrs) = crate::runtime::carray_ref::ref_attrs(list) {
            return self.carray_ref_at(&attrs, idx);
        }
        // An Array's `$!reified` (its `IterationBuffer` view) holds
        // Scalar containers in Rakudo: a slot reads as the element's
        // container, the one `@a[$i].VAR` and `atposref` hand out, so a
        // bind to it writes through to the Array (#12698).
        // A slot bound to a bare value (`nqp::bindpos`, `BIND-POS`)
        // has no container, so it reads as that value.
        if list.is_iteration_buffer_view() {
            if let Some(bare) = reified_slot_bound_value(list, idx) {
                return Ok(bare);
            }
            if let Some(cell) = reified_slot_container(list, idx) {
                return Ok(cell);
            }
        }
        crate::runtime::nqp_backing::elem_at(list, idx).map(|e| e.unwrap_or(Value::NIL))
    }


}

/// The value slot `idx` of an `IterationBuffer` view was bound to, when it
/// holds no container: a bare value bound into an element sits in a
/// read-only holder cell ([`Value::bound_element`]), which is no Scalar.
/// `None` for any other slot.
// Cost: O(1).
fn reified_slot_bound_value(view: &Value, idx: i64) -> Option<Value> {
    let elem = crate::runtime::nqp_backing::elem_at(view, idx).ok()??;
    match elem.view() {
        ValueView::ContainerRef(cell)
            if cell.readonly_kind() == Some(crate::ast::ReadonlyKind::Immutable) =>
        {
            Some(cell.load())
        }
        _ => None,
    }
}

/// The container of slot `idx` of an Array's `$!reified` view; `None`
/// past the end or for a hole, which read as the op's plain answer.
// Cost: O(1) (the slot is promoted to a shared cell once).
fn reified_slot_container(view: &Value, idx: i64) -> Option<Value> {
    // A buffer of bare values hands out no container (#20121).
    if let ValueView::Array(data, _) = view.view()
        && data.bare_slots.load(std::sync::atomic::Ordering::Relaxed)
    {
        return None;
    }
    let len = crate::runtime::nqp_ops_list::nqp_elems_len_of(view)?;
    let i = crate::runtime::nqp_backing::resolve_index(idx, len).ok()?;
    if i >= len || crate::runtime::nqp_ops_list::nqp_elem_at(view, i).is_none_or(|e| e.is_nil()) {
        return None;
    }
    view.array_slot_ref(i, true)
        .filter(|cell| matches!(cell.view(), ValueView::ContainerRef(_)))
}
