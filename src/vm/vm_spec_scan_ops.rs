//! Ops of a compiled body (ADR-22989) that look at each of several plain
//! values: `x (elem) @list`, and a comparison with a Junction
//! (`$v == any(1, 2, 3)`). Values that could run user code are left to the
//! frame.

use super::vm_method_kernel_value::{self as kv, KV, NumCmp};
use super::*;
use crate::value::JunctionKind;

impl Interpreter {
    /// `needle (elem) list`, for a plain needle and an Array or List of plain
    /// values: `===` with one of them (`set_contains`).
    // Cost: O(n), n = elements of `list`.
    pub(super) fn spec_elem_of(&self, needle: &Value, list: &Value) -> Option<bool> {
        if !self.dispatch.user_declared_infix_ops.is_empty() || !needle.is_builtin_scalar() {
            return None;
        }
        let list = list.deref_container().into_descalarized();
        let ValueView::Array(source, _) = list.view() else {
            return None;
        };
        let items = super::vm_list_assign_contents::private_source(&source);
        if items.is_lazy()
            || items.composition.is_composed()
            || !items.iter().all(Value::is_builtin_scalar)
        {
            return None;
        }
        Some(
            items
                .iter()
                .any(|item| crate::runtime::utils::values_identical(item, needle)),
        )
    }

    /// `a cmp b` where one side is a Junction of plain numbers and the other
    /// one a plain number: the Junction of the answers. `!=` is `not ==`, so it
    /// is the one Bool that denies the Junction `==` makes.
    // Cost: O(e), e = eigenstates.
    #[inline(never)]
    pub(super) fn spec_junction_cmp(&self, cmp: NumCmp, a: &Value, b: &Value) -> Option<Value> {
        if !self.dispatch.user_declared_infix_ops.is_empty() {
            return None;
        }
        if matches!(cmp, NumCmp::Ne) {
            let equal = self.spec_junction_cmp(NumCmp::Eq, a, b)?;
            return Some(Value::truth(!junction_truth(&equal)?));
        }
        let one = |a: &Value, b: &Value| -> Option<Value> {
            Some(match super::vm_spec_exec_arith::rat_cmp(cmp, a, b) {
                Some(holds) => Value::truth(holds),
                None => kv::num_cmp(cmp, &KV::of(a)?, &KV::of(b)?)?.into_value(),
            })
        };
        let (kind, answers) = match (a.view(), b.view()) {
            (ValueView::Junction { kind, values }, _) if b.is_builtin_scalar() => (
                kind,
                values.iter().map(|v| one(v, b)).collect::<Option<Vec<_>>>(),
            ),
            (_, ValueView::Junction { kind, values }) if a.is_builtin_scalar() => (
                kind,
                values.iter().map(|v| one(a, v)).collect::<Option<Vec<_>>>(),
            ),
            _ => return None,
        };
        Some(Value::junction(kind, answers?))
    }
}

/// The truth of a Junction of Bools, such as a comparison answers.
// Cost: O(e), e = eigenstates.
pub(super) fn junction_truth(v: &Value) -> Option<bool> {
    let ValueView::Junction { kind, values } = v.view() else {
        return None;
    };
    let mut held = 0usize;
    for v in values.iter() {
        let ValueView::Bool(b) = v.view() else {
            return None;
        };
        held += usize::from(b);
    }
    Some(match kind {
        JunctionKind::Any => held > 0,
        JunctionKind::All => held == values.len(),
        JunctionKind::One => held == 1,
        JunctionKind::None => held == 0,
    })
}
