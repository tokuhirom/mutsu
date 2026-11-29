//! `.elems` on a Seq nothing has read yet, answered from its source's
//! count-only without reifying it (#19499): `%h.keys.elems`, `@a.keys.elems`.
//! Both method-call opcodes (`CallMethod`, `CallMethodMut`) ask here before
//! they reify a Seq receiver.

use super::*;

impl Interpreter {
    /// `.elems` on an unread Seq whose source knows its count (`%h.keys`,
    /// `@a.keys`), answered without reifying it (#19499); the receiver may
    /// be the Seq or a Scalar holding it. `None` for every other call.
    // Cost: O(1).
    pub(super) fn unread_seq_elems(target: &Value, method: &str, args: &[Value]) -> Option<Value> {
        if method != "elems" || !args.is_empty() {
            return None;
        }
        let seq = target.deref_container();
        let ValueView::Seq(body) = seq.view() else {
            return None;
        };
        body.unread_known_count().map(|n| Value::int(n as i64))
    }
}
