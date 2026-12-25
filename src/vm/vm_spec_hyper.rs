//! `@a>>.name` in a compiled body (ADR-22989) for a pure method of plain
//! scalars: the frame's own per-element call, without its preamble for
//! elements that are lists, objects or stepped in place.

use super::vm_spec_ops::SOp;
use super::*;

/// The op for `op` when it is a hyper call of a method that only reads a
/// scalar and answers one.
// Cost: O(1).
pub(super) fn hyper_shape(body: &CompiledCode, op: &OpCode) -> Option<SOp> {
    let OpCode::HyperMethodCall {
        name_idx,
        arity: 0,
        modifier_idx: None,
        quoted: false,
        arg_sources_idx: None,
        ..
    } = op
    else {
        return None;
    };
    matches!(
        body.const_sym(*name_idx).as_str(),
        "sign" | "abs" | "WHICH" | "Str" | "Num" | "Int" | "floor" | "ceiling"
    )
    .then_some(SOp::HyperScalar(*name_idx))
}

impl Interpreter {
    /// `list>>.method` over plain scalars. `None`, having changed nothing,
    /// for any other list or element, a warning or an error: the methods are
    /// pure, so the frame runs the whole call again.
    // Cost: O(n) native method calls, n = elements.
    #[inline(never)]
    pub(super) fn spec_hyper_scalar(&mut self, method: Symbol, list: &Value) -> Option<Value> {
        let list = list.deref_container().into_descalarized();
        let ValueView::Array(source, kind) = list.view() else {
            return None;
        };
        let items = super::vm_list_assign_contents::private_source(&source);
        if items.is_lazy() || items.composition.is_composed() {
            return None;
        }
        let mut out = Vec::with_capacity(items.len());
        for item in items.iter() {
            if item.is_proxy_value() {
                return None;
            }
            let item = item.deref_container();
            if !super::vm_scalar_row_front::is_inert_scalar_receiver(&item)
                || self.types.wrap_chains_may_reach(&item)
                || self.native_lever_a_user_override_sym(&item, method)
            {
                return None;
            }
            out.push(self.try_native_method(&item, method, &[])?.ok()?);
        }
        let kind = if kind.is_real_array() {
            crate::value::ArrayKind::Array
        } else {
            crate::value::ArrayKind::List
        };
        Some(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(out)),
            kind,
        ))
    }
}
