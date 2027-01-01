//! Ops of a compiled body (ADR-22989) that look at each of several plain
//! values: `x (elem) @list`, and a comparison with a Junction
//! (`$v == any(1, 2, 3)`); and a slice of an Array. Values that could run
//! user code are left to the frame.

use super::vm_method_kernel_value::{self as kv, KV, NumCmp};
use super::*;
use crate::value::JunctionKind;
use crate::value::container_lock::ContainerStructGuard;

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
        if items.is_lazy() || items.composition.is_composed() {
            return None;
        }
        let mut found = false;
        for item in items.iter() {
            // An element that was handed out (`@a[0..1]`) sits in its container.
            let held;
            let item = if item.is_container_ref() {
                held = item.deref_container();
                &held
            } else {
                item
            };
            if !item.is_builtin_scalar() {
                return None;
            }
            found = found || crate::runtime::utils::values_identical(item, needle);
        }
        Some(found)
    }

    /// `array[from..to]` of an ordinary Array and two Ints within reach,
    /// `array[from..*]` or `array[i, j]`: the List of the elements' containers, as the frame's
    /// op makes it.
    // Cost: O(k), k = selected elements.
    pub(super) fn spec_slice_cells(&mut self, array: &Value, range: &Value) -> Option<Value> {
        let within = |len: usize| -> bool {
            if super::vm_subscript_invocant_ref::endless_range_in_reach(range, len).is_some() {
                return true;
            }
            let (from, to) = match range.view() {
                ValueView::Array(picks, kind) => {
                    return !kind.is_itemized()
                        && !kind.is_lazy()
                        && picks.lazy_tail.is_none()
                        && picks.iter().all(|pick| match pick.view() {
                            ValueView::Int(i) => usize::try_from(i).is_ok_and(|i| i < len),
                            _ => false,
                        });
                }
                ValueView::Range(from, to) => (from, to.checked_add(1)),
                ValueView::RangeExcl(from, to) => (from, Some(to)),
                _ => return false,
            };
            from >= 0
                && to.is_some_and(|to| from <= to && usize::try_from(to).is_ok_and(|to| to <= len))
        };
        {
            let _look = ContainerStructGuard::acquire_for(None, array);
            let ValueView::Array(items, kind) = array.view() else {
                return None;
            };
            if kind.is_immutable_list()
                || kind.is_lazy()
                || items.lazy_tail.is_some()
                || items.has_native_backing()
                || items.composition.is_composed()
                || !within(items.len())
            {
                return None;
            }
        }
        if self.user_subscript_routine_may_answer(false)
            || self.dispatch.lexical_postcircumfix_in_scope()
        {
            return None;
        }
        let below = self.stack.len();
        self.stack.push(array.clone());
        self.stack.push(range.clone());
        let cells = self.take_subscript_slice_cells(true, false);
        self.stack.truncate(below);
        cells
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
