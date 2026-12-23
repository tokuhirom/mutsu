//! The zen slice (`$x[]`, `$x<>`, `$x{}`): the `DeitemizeZen` opcode's value
//! transform.

use super::*;

impl Interpreter {
    /// The `DeitemizeZen` opcode's whole transform, shared with TRIR's
    /// (ADR-20992 B.6): a lazy match is itself (`$/<>`; its `view()` would
    /// build it), anything else is [`crate::vm::vm_zen_slice::deitemize_zen`].
    // Cost: O(1).
    pub(crate) fn zen_slice_value(val: Value) -> Value {
        if val.is_lazy_match_value() {
            val
        } else {
            deitemize_zen(val)
        }
    }
}

/// Strip one level of itemization: an itemized Array/List, Hash or Slip
/// loses its item flag, a `Scalar` wrapper unwraps, and every other value
/// is itself (`(1..3)<>` is the Range, as in Rakudo).
// Cost: O(1).
pub(crate) fn deitemize_zen(val: Value) -> Value {
    // A variable's container cell reads as the value it holds.
    let val = if val.is_container_ref() {
        val.deref_container()
    } else {
        val
    };
    match val.view() {
        ValueView::Array(items, kind) if kind.is_itemized() => {
            Value::array_with_kind(items.clone(), kind.decontainerize())
        }
        // A Hash and a Slip carry their itemization as a flag on the
        // value (ADR-0040), so the zen slice clears that flag:
        // `$%h<>.raku` is `{}`, not `${}`.
        ValueView::Hash(_) if val.hash_is_itemized() => val.clone().with_hash_itemized(false),
        ValueView::Slip(_) if val.slip_is_itemized() => val.clone().with_slip_itemized(false),
        ValueView::Instance { .. } if val.instance_is_itemized() => {
            val.clone().with_instance_itemized(false)
        }
        // A `$`-held Seq is itemized on its handle (`SeqView::ItemSeq`):
        // the bare handle reads the same reification core.
        ValueView::Seq(body) if body.view() == crate::value::SeqView::ItemSeq => {
            Value::seq_body(body.as_bare_seq_view())
        }
        // So is a `$`-held List that reifies as it is read (`$seq.list`).
        ValueView::Seq(body) if body.view() == crate::value::SeqView::ItemList => {
            Value::seq_body(body.as_list_view())
        }
        ValueView::Scalar(inner) if inner.is_container_ref() => inner.deref_container(),
        ValueView::Scalar(inner) => (*inner).clone(),
        _ => val,
    }
}
