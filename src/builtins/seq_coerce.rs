// Pure `.Seq` coercion over structural receivers (Seq/Array/Slip/Range and bare
// scalars). These carry no interpreter state: they wrap the receiver's elements
// in a `Seq`. Single authoritative impl shared by the bytecode VM
// (native dispatch) and the interpreter's `dispatch_seq_coercion`.
//
// Receivers whose `.Seq` needs interpreter state / a carrier — a `Supply`
// (drains its on-demand callback / value buffer), a `LazyList` (forced through
// the lazy bridge), or a `Buf`/`Blob` Instance (reads the `bytes` attribute) —
// return `None` here and are handled by the interpreter.
//
// Spec: https://docs.raku.org/routine/Seq

use crate::runtime::utils::value_to_list;
use crate::value::{Value, ValueView};

/// Coerce a structural receiver to a `Seq`, or `None` to fall through to the
/// interpreter (Supply / LazyList / any Instance — including Buf/Blob and
/// generic objects, which the interpreter wraps after its special-cases).
pub(crate) fn to_seq_structural(target: &Value) -> Option<Value> {
    match target.view() {
        // A List view of a Seq (`.cache`, `$seq.list`) becomes a Seq over the
        // same elements.
        ValueView::Seq(body)
            if matches!(
                body.view(),
                crate::value::SeqView::List | crate::value::SeqView::ItemList
            ) =>
        {
            Some(Value::seq_body(body.as_bare_seq_view()))
        }
        ValueView::Seq(_) => Some(target.clone()),
        // The Seq of a BagHash's listing is a listing too: what takes it whole
        // gets plain pairs (`quanthash_weights`).
        ValueView::Array(items, kind) if items.quanthash_listing && kind.is_immutable_list() => {
            Some(Value::seq_bare_values(items.to_vec()))
        }
        // A multi-dimensional shaped array's Seq is its leaves (#14248).
        ValueView::Array(items, ..) => Some(Value::seq(
            crate::value::shaped_array::shaped_array_iteration_leaves(target)
                .unwrap_or_else(|| items.to_vec()),
        )),
        ValueView::Slip(items) => Some(Value::seq(items.to_vec())),
        // An unbounded range of any element type: its lazy `.succ` sequence.
        _ if let Some(ll) = crate::runtime::unbounded_range::lazy_list(target) => {
            Some(Value::lazy_list(crate::gc::Gc::new(ll)))
        }
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => Some(Value::seq(value_to_list(target))),
        // `Any.Seq` is `self.list.Seq`, and a hash's (or Set/Bag/Mix's) list is its
        // Pairs: `%h.Seq` is `(:a(1),).Seq`, NOT a one-element Seq holding the
        // hash (#10758). The receiver is decontainerized, so an itemized hash
        // decomposes too.
        ValueView::Bag(_, true) | ValueView::Mix(_, true) => Some(Value::seq_bare_values(
            crate::runtime::utils::value_to_list_for_receiver(target),
        )),
        ValueView::Hash(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => Some(
            Value::seq(crate::runtime::utils::value_to_list_for_receiver(target)),
        ),
        // A `Capture`'s list is its positional part.
        ValueView::Capture { positional, .. } => Some(Value::seq(positional.to_vec())),
        // Supply (carrier), LazyList (lazy bridge), a Channel (its on-demand
        // receive Seq, #12727), and any Instance (Buf/Blob byte read, or the
        // generic 1-element wrap) are left to the interpreter.
        // A list explicitly marked `.lazy` stays lazy (`(1,2,3).lazy.Seq.is-lazy`
        // is `True`).
        ValueView::LazyList(ll)
            if ll
                .env
                .get("__mutsu_preserve_lazy_on_array_assign")
                .is_some() =>
        {
            if ll.in_list_context() {
                return Some(Value::lazy_list(crate::gc::Gc::new(ll.with_seq_context())));
            }
            Some(target.clone())
        }
        // A `but`-mixin may carry a user `Seq` method (Red's `ResultSeq` does:
        // `$rs but CMModel[...]`); only the interpreter dispatches to it.
        ValueView::LazyList(_)
        | ValueView::Channel(_)
        | ValueView::Instance { .. }
        // A type object of a class with its own `iterator` is read through it
        // (`Any.Seq` is `Seq.new(self.iterator)`); only the interpreter can
        // ask the class.
        | ValueView::Package(_)
        | ValueView::Mixin(..) => None,
        // A bare scalar becomes a one-element Seq (matches the interpreter's
        // `other => Seq([other])` tail).
        _ => Some(Value::seq(vec![target.clone()])),
    }
}
