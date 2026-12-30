//! Reading the elements of a hyper method's invocant.

use super::*;
use crate::value::SeqBody;
use std::sync::Arc;

/// The elements a hyper walks over.
///
/// This is deliberately **not** `value_to_list`, which answers a different
/// question: how many elements a value contributes to a flattening list
/// assignment. There an itemized list is one element, and rightly so — `my @x =
/// $(1, 2)` has one. But itemization is a property of the *container* the value
/// sits in, not of the list `>>` is walking, so Rakudo hypers straight into it:
/// `$(:a(1), :b(2))>>.key` is `("a", "b")`, where reading it as a single element
/// gave the one-element `($("a", "b"),)` and every downstream operation then saw
/// one thing (`.sort` on it is a no-op — how `DBIish`'s `$installed>>.key.sort`
/// came out unsorted).
///
/// Nested itemization is untouched: the *elements* keep theirs, because
/// `itemize_if_descended` restores it per element.
pub(super) fn hyper_source_items(target: &Value) -> Vec<Value> {
    match target.view() {
        ValueView::Array(items, kind) if kind.is_itemized() => items.to_vec(),
        _ => crate::runtime::value_to_list(target),
    }
}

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

/// Read the elements that are not there: a method called on such an element of
/// a slice sees the default of its hash or array, not the place it would have.
// Cost: O(n) tag tests, n = items.
pub(super) fn read_missing_elements(items: &mut [Value]) {
    for item in items {
        item.read_missing_element();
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

/// The receiver's name when a hyper coerces a type object.
// Cost: O(n), n = length of the name.
pub(super) fn coercion_name(
    source: &Value,
    index: usize,
    cell: Option<&crate::value::ContainerCell>,
    method: Symbol,
) -> Option<String> {
    if !crate::sym_in!(method, "Str" | "Stringy" | "Numeric" | "Int") {
        return None;
    }
    super::vm_element_operand_name::list_element_name(source, &Value::NIL, index)
        .or_else(|| cell?.descriptor_name().map(|sym| sym.resolve()))
}

impl Interpreter {
    /// Give a coercion of an undefined leaf its element's descriptor for
    /// the duration of the call, including a resumed warning.
    // Cost: O(1) plus method dispatch and the name of an undefined leaf.
    pub(super) fn with_hyper_operand<T>(
        &mut self,
        name: Option<String>,
        body: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if let Some(name) = name {
            let saved = self
                .io
                .element_operand_names
                .replace(Box::new([Some(name), None]));
            let result = body(self);
            self.io.element_operand_names = saved;
            return result;
        }
        body(self)
    }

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
