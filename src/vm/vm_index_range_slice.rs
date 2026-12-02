//! The ordinary `$list[a..b]` slice, answered without the general
//! subscript path's preamble (#19686).
//!
//! The general path (`exec_index_op_with_positional`) runs a long sequence of
//! index-shape probes (containers, proxies, Failures, mixins, allomorphs,
//! lazy Seqs, itemized indices, ...) before it reaches the `(Array, Range)`
//! arm, about 4k instructions for a three-element slice. A plain immutable
//! `List`, or an itemized one, sliced by an in-range `Int` Range of values
//! (none of them a variable's container, which the slice keeps: #19883)
//! takes none of those detours: its answer is the selected elements, as a
//! `List`.

use super::*;

impl Interpreter {
    /// The elements of the slice the top two stack values (target, index)
    /// select, when they are an in-range `Int` Range (`a..b` or `a..^b`)
    /// over a plain `List` or itemized `List` whose selected elements are all
    /// plain values. `None` sends the subscript to the general path, which
    /// owns every other shape (an `Array`'s containers, a hole, a miss, a
    /// user `postcircumfix`). The stack is only peeked.
    // Cost: O(k), k = the selected elements.
    pub(super) fn index_fast_path_range_slice(&self) -> Option<Vec<Value>> {
        if self.dispatch.skip_postcircumfix_overload {
            return None;
        }
        let n = self.stack.len();
        if n < 2 {
            return None;
        }
        let (target, index) = (&self.stack[n - 2], &self.stack[n - 1]);
        let (first, last) = match index.view() {
            ValueView::Range(a, b) => (a, b),
            ValueView::RangeExcl(a, b) => (a, b.checked_sub(1)?),
            _ => return None,
        };
        if first < 0 || last < first {
            return None;
        }
        let ValueView::Array(items, kind) = target.view() else {
            return None;
        };
        if !matches!(
            kind,
            crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
        ) {
            return None;
        }
        let selected = {
            // As the element fast path: read under the node's stripe (one
            // relaxed load until a second mutator thread exists).
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
            (first..=last)
                .map(|i| {
                    // A List element that is a variable's container stays
                    // that container in a slice (`slice_array_entry`,
                    // #19883), which `plain_positional_read` would read
                    // through: the general path hands it back.
                    if items.get(i as usize).is_some_and(|v| v.is_container_ref()) {
                        return None;
                    }
                    items.plain_positional_read(kind, i).filter(|v| {
                        !v.is_container_ref() && !matches!(v.view(), ValueView::Scalar(_))
                    })
                })
                .collect::<Option<Vec<Value>>>()?
        };
        // A user `postcircumfix:<[ ]>` candidate outranks the CORE subscript.
        if self.user_subscript_routine_may_answer(true) {
            return None;
        }
        Some(selected)
    }
}
