//! The value of a `.map` block that answers one container, without the list
//! and the Slip it is spelled with (`CompiledCode::note_tail_items`).

use super::*;

impl Interpreter {
    /// What `|($_,)` at op `ip`, the value of a `.map` block, comes to: the
    /// topic's container, or its value when it is read-only. `None` when the
    /// ops have to say: a topic without a container of its own, one that holds
    /// anything but a plain value or an object.
    // Cost: O(1).
    #[inline]
    pub(super) fn tail_topic_item(&self, code: &CompiledCode, ip: usize) -> Option<Value> {
        if code.tail_items.is_empty() || !code.is_tail_item(ip) || !self.topic_lives_in_env(code) {
            return None;
        }
        let topic = self.env().get_sym(crate::symbol::wk::topic())?;
        let read_only = self.lexicals.is_readonly("_");
        let ValueView::ContainerRef(cell) = topic.view() else {
            return (read_only && is_plain_item(topic)).then(|| topic.clone());
        };
        let held = cell.load();
        if !is_plain_item(&held) {
            return None;
        }
        Some(if read_only { held } else { topic.clone() })
    }

    /// Whether the value on the stack is what `|(VALUE,)` at op `ip`, the value
    /// of a `.map` block, comes to.
    // Cost: O(1).
    #[inline]
    pub(super) fn tail_item_is_ready(&self, code: &CompiledCode, ip: usize) -> bool {
        !code.tail_items.is_empty()
            && code.is_tail_item(ip)
            && self.stack.last().is_some_and(|item| match item.view() {
                ValueView::ContainerRef(cell) => is_plain_item(&cell.load()),
                _ => is_plain_item(item),
            })
    }
}

/// Whether a list literal takes `item` as it is, and a loop appends it as it
/// is: a plain defined value or an object, but no Failure, which is thrown
/// where it is not expected.
// Cost: O(1).
fn is_plain_item(item: &Value) -> bool {
    match item.view() {
        ValueView::Int(_) | ValueView::Num(_) | ValueView::Str(_) | ValueView::Bool(_) => true,
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } => {
            !crate::value::failure_class::is_failure_class(class_name)
                && !crate::value::value_buf::has_buf_elems(&attributes)
        }
        _ => false,
    }
}
