//! The per-item bind of a `for @a { ... }` loop whose `$_` lives in the loop's
//! own topic slot and is the element's container (ADR-0045).
//!
//! The general driver (`exec_for_loop_body_from`) decides per item what kind
//! of item it is, whether it aliases, what has to be written back, and what is
//! read-only, and keeps a second copy of the topic in the env for the
//! writebacks that go by name. For a plain implicit-topic loop over a live
//! Array those answers are the same for every ordinary element: the topic is
//! the element's cell, so nothing is written back and nobody reads the env's
//! copy. This module binds such an element, and leaves every other one (a
//! type object or a hole, a `Proxy`, the end of the array) to the driver.

use super::vm_control_ops::ForLoopSpec;
use super::vm_element_operand_name::ArrayTopic;
use super::vm_for_loop_alias::{ForElementAlias, live_element_cell};
use super::vm_for_loop_body::LoopItemSink;
use super::vm_for_loop_items::ForItemIter;
use super::*;

/// What the bind needs, settled once per loop.
pub(super) struct TopicElementBind {
    slot: usize,
    /// The array's name, which a new cell learns.
    source: String,
}

impl TopicElementBind {
    /// The bind for a loop that has nothing to do per item but alias its topic
    /// to the element. `writable` is whether the loop's topic is.
    // Cost: O(s), s = length of the source's name.
    pub(super) fn for_loop(
        spec: &ForLoopSpec,
        alias: &ForElementAlias,
        source: Option<&str>,
        writable: bool,
    ) -> Option<Self> {
        // Asked again: the driver turns the sink of a loop over a tagged source
        // into `Topic` for the writebacks alone.
        let LoopItemSink::TopicSlot(slot) = LoopItemSink::of(spec) else {
            return None;
        };
        let ForElementAlias::ArrayIndex(name, _) = alias else {
            return None;
        };
        let plain = writable
            && spec.topic_slot_alias
            && source == Some(name.as_str())
            && spec.param_idx.is_none()
            && spec.param_local.is_none()
            && spec.arity <= 1
            && spec.source_var_names.is_empty()
            && !(spec.is_rw
                || spec.do_writeback
                || spec.kv_mode
                || spec.values_mode
                || spec.fatal_items
                || spec.threaded
                || spec.loop_var_wraps_element
                || spec.source_has_bare_items);
        plain.then(|| TopicElementBind {
            slot,
            source: name.clone(),
        })
    }
}

impl Interpreter {
    /// Bind the topic to the next element of a live source, and answer its
    /// index and cell. `None`: the general driver has to look at the element,
    /// and nothing has changed.
    // Cost: O(1).
    pub(super) fn bind_topic_element(
        &mut self,
        bind: &TopicElementBind,
        items: &mut ForItemIter<'_>,
        array_topic: &mut ArrayTopic,
    ) -> Option<(usize, Value)> {
        let ForItemIter::Live { array, next } = items else {
            return None;
        };
        let idx = *next;
        let cell = live_element_cell(array, idx, &bind.source)?;
        *next += 1;
        array_topic.bind(self, None, &cell);
        self.locals[bind.slot] = cell.clone();
        // The body may have cleared or replaced these.
        let topic = &mut self.topic_state;
        if topic.topic_source_var.as_deref() != Some(bind.source.as_str()) {
            topic.topic_source_var = Some(bind.source.clone());
        }
        super::vm_for_loop_slot_bind::set_quanthash_bind_params(topic, &[]);
        self.lexicals.unmark_readonly("_");
        Some((idx, cell))
    }
}
