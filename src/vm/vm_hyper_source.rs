//! Reading the elements of a hyper method's invocant.

use super::*;
use crate::value::SeqBody;
use std::sync::Arc;

/// A slice can hand out a missing entry in a cell. Step the entry itself.
// Cost: O(1).
pub(super) fn unwrap_slice_entry(item: &mut Value) {
    if let ValueView::ContainerRef(cell) = item.view()
        && let entry = cell.load()
        && entry.is_hash_entry_ref_value()
    {
        *item = entry;
    }
}

/// A postfix step changes the container that the next pull may inspect.
/// In particular, squish compares against the previously yielded element.
pub(super) struct StepSource {
    body: Arc<SeqBody>,
    limit: usize,
}

impl StepSource {
    // Cost: O(d), d = pipeline depth.
    pub(super) fn take(target: &Value, method: &str) -> Option<Self> {
        if !matches!(method, "postfix:<++>" | "postfix:<-->") {
            return None;
        }
        let source = super::vm_gather_seq::gather_stream_source(target)?;
        let body = source.seq_body_of()?;
        let finite = body.gather_source().is_some_and(
            |list| matches!(list.view(), ValueView::LazyList(ll) if ll.pipe_bottoms_out_finite()),
        );
        let limit = if finite {
            usize::MAX
        } else {
            super::vm_helpers_lazy::EAGER_FORCE_CAP
        };
        Some(Self { body, limit })
    }

    // Cost: O(1) amortized plus the work to produce the next item.
    pub(super) fn pull(
        &self,
        vm: &mut Interpreter,
        index: usize,
    ) -> Result<Option<Value>, RuntimeError> {
        vm.reify_seq_body_prefix(&self.body, index + 1)?;
        let item = self.body.live_generation().get(index).cloned();
        if index >= self.limit && item.is_some() {
            return Err(RuntimeError::cannot_lazy("hyper"));
        }
        Ok(item)
    }
}

impl Interpreter {
    // Cost: O(n), n = elements of a deferred Seq source (reified once).
    /// Mark a Seq hyper target as consumed (single-use semantics), reifying a
    /// deferred source first if needed, so the static `hyper_source_items`
    /// reader sees its elements (ADR-0058: `take` hands a genuinely deferred
    /// source's elements to the caller instead of storing them, see
    /// `SeqBody::store_taken_elements`).
    pub(super) fn consume_hyper_seq_target(&mut self, target: &Value) -> Result<(), RuntimeError> {
        if let ValueView::Seq(body) = target.view() {
            let body = std::sync::Arc::clone(&body);
            let (items, _) = self.take_seq_body(&body)?;
            body.store_taken_elements(items);
            return Ok(());
        }
        self.read_hyper_seq(target.descalarize(), crate::value::HyperRead::Iterator)
    }
}
