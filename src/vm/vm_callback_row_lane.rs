//! `.sort(&by)` and `.first(&matcher)` in the method-site lane (#17530).
//!
//! The lane (`vm_method_site_lane`) answers a call from the row the table has
//! for the receiver's shape. Two kinds of row are out of its reach: an
//! `OWNER_ONLY` row (`Any.sort` with a comparator), and a row that consumes
//! its receiver, when that is a `Seq` (`%h.keys.first({ ... })`). Both went
//! through the whole method path, 15,000-50,000 instructions in front of a
//! list of one element.
//!
//! The site remembers such a row like any other, and [`callback_receiver_ok`]
//! asks on each call what the full path would have asked of the receiver. A
//! `Seq` has to be a temporary that nothing has read: its elements are there
//! and nobody can find it consumed afterwards, so the routine takes it as it
//! is, which is what the full path hands it too (`SeqBody::is_sole_unread`).
//!
//! A `.sort` with an argument hands out values, never the array's element
//! containers (`vm_element_producers`), so nothing about the call depends on
//! where its answer goes.
//!
//! [`callback_receiver_ok`]: Interpreter::callback_receiver_ok

use super::*;
use crate::builtins::method_table::{self, Receiver, RowFlags, RowId};
use crate::value::DispatchShape;

/// The methods this lane answers on a `Seq`.
// Cost: O(1).
#[inline]
pub(super) fn takes_seq(method: Symbol) -> bool {
    crate::sym_in!(method, "sort" | "first")
}

/// The row answering `method` called with one callback on `receiver`, for the
/// methods and receivers of this lane.
// Cost: O(o * m), o = the receiver type's owners, m = the rows an owner has
// for the name. The site's memo keeps the answer.
pub(super) fn callback_row(receiver: Receiver, method: Symbol, arity: usize) -> Option<RowId> {
    let listed = match receiver.shape {
        DispatchShape::Array | DispatchShape::List => method == crate::sym!("sort"),
        DispatchShape::Seq => takes_seq(method),
        _ => false,
    };
    if arity != 1 || receiver.type_object || !listed {
        return None;
    }
    crate::builtin_types::catalog::builtin_type_mro_syms(receiver.shape.type_name())?
        .iter()
        .find_map(|owner| {
            method_table::owner_rows_at(*owner, method, arity)
                .find(|id| method_table::row(*id).needs_interp())
        })
}

/// Whether `row`, remembered for a receiver of `shape`, came from
/// [`callback_row`]: the table's own lookup answers no owner-only row, and
/// the lane gives a `Seq` its shape for these rows alone.
// Cost: O(1).
#[inline]
pub(super) fn is_callback_row(shape: DispatchShape, row: RowId) -> bool {
    shape == DispatchShape::Seq || method_table::row(row).flags.contains(RowFlags::OWNER_ONLY)
}

impl Interpreter {
    /// Whether the call of a [`callback_row`] on `self.stack[base]` with the
    /// argument above it may go straight to the row's routine.
    // Cost: O(1); a `Seq` that is a `Pure` cursor is run to its end, as the
    // routine would.
    pub(super) fn callback_receiver_ok(&self, base: usize) -> bool {
        let [target, callback] = &self.stack[base..] else {
            return false;
        };
        if !matches!(callback.view(), ValueView::Sub(_)) {
            return false;
        }
        match target.view() {
            ValueView::Seq(body) => {
                let body = std::sync::Arc::clone(&body);
                // The stack's handle and the one just made.
                body.is_sole_unread(2)
            }
            ValueView::Array(items, kind) => {
                !(kind.is_lazy()
                    || items.composition.is_composed()
                    || items.has_native_backing()
                    || items.shape.is_some()
                    || items.row_view
                    || items.bound_slice)
            }
            _ => false,
        }
    }
}
