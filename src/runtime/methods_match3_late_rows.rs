//! The routines behind the late rows `dispatch_method_by_name_3` reaches by
//! the receiver's MRO (ADR-11276 §9.139) that are not one of that cascade's
//! own `dispatch_*` helpers.

use super::*;
use crate::symbol::Symbol;
use crate::value::ValueView;

/// See [`Interpreter::unpulled_counting_iterator`].
enum CountingIterator {
    Builtin(Value),
    User(Value),
}

impl Interpreter {
    /// `Seq.Numeric`: the count of a `Seq` backed by a `PredictiveIterator`
    /// (its `count-only`), or its elements'. `None` for any other receiver.
    // Cost: O(1), plus the iterator's `count-only`.
    pub(crate) fn seq_numeric_late(&mut self, target: &Value) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Seq(items) = target.view() else {
            return None;
        };
        // An iterator that was read to its end has no elements left to count.
        if items.unpulled_iterator().is_some()
            && let Some(iter) = self.types.predictive_seq_iter_for(items.identity())
        {
            return Some(self.call_method_with_values(iter, "count-only", vec![]));
        }
        Some(Ok(Value::int(items.len() as i64)))
    }

    /// The `count-only` of the iterator a `Seq.new($iterator)` nothing has
    /// pulled will pull from, or `None` when the receiver is not such a Seq or
    /// its iterator cannot predict its count (a lazy source, a plain
    /// `does Iterator` class). Rakudo's `Seq.elems` asks a
    /// `PredictiveIterator`'s `count-only`, which advances nothing, so the Seq
    /// and the iterator stay usable afterwards. mutsu's built-in iterator over
    /// an element array (`@a.iterator`, `(1..5).iterator`) predicts its count
    /// as Rakudo's array and range iterators do; a user class predicts it when
    /// it does `PredictiveIterator` (#21553), and its `count-only` is called.
    // Cost: O(1) for an array-backed iterator; a user iterator's `count-only`.
    pub(crate) fn seq_unpulled_count_only(
        &mut self,
        target: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        match self.unpulled_counting_iterator(target)? {
            CountingIterator::Builtin(count) => Some(Ok(count)),
            // The user's `count-only` is user code, called on the iterator
            // as `Seq.Numeric` calls it (`seq_numeric_late`).
            CountingIterator::User(iterator) => {
                Some(self.call_method_with_values(iterator, "count-only", vec![]))
            }
        }
    }

    /// Whether [`Self::seq_unpulled_count_only`] answers `target` without
    /// pulling it, decided without calling a user `count-only` (the guard
    /// asks before the row runs, and the row calls it once).
    // Cost: O(1).
    pub(crate) fn seq_predicts_count(&mut self, target: &Value) -> bool {
        self.unpulled_counting_iterator(target).is_some()
    }

    /// The iterator behind an unpulled `Seq.new($iterator)` that knows its
    /// count: a built-in one over an element array (its count, read off its
    /// attributes) or a user class doing `PredictiveIterator`.
    // Cost: O(1).
    fn unpulled_counting_iterator(&mut self, target: &Value) -> Option<CountingIterator> {
        let ValueView::Seq(body) = target.view() else {
            return None;
        };
        let iterator = body.unpulled_iterator()?;
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = iterator.view()
        else {
            return None;
        };
        if class_name != crate::sym!("Iterator") {
            return self
                .type_matches_value("PredictiveIterator", &iterator)
                .then(|| CountingIterator::User(iterator.clone()));
        }
        // Only an iterator over a plain element array (`@a.iterator`,
        // `(1..5).iterator`) predicts its count: a `.map`/`.grep` stream or a
        // `squish` scan counts by running, like Rakudo's.
        if !attributes.contains_key("items")
            || attributes.contains_key(crate::value::MAP_GREP_STREAM_ATTR)
            || attributes.contains_key("squish_source")
        {
            return None;
        }
        self.iterator_count_only_from_attrs(&attributes.to_map())
            .ok()
            .flatten()
            .map(CountingIterator::Builtin)
    }

    /// `Date.Date` / `.DateTime` (and `DateTime`'s) on a type object: the
    /// coercion's own type object. `None` for an instance, whose answer is
    /// the temporal rows'.
    // Cost: O(1).
    pub(crate) fn temporal_type_coercion_late(target: &Value, to: &str) -> Option<Value> {
        matches!(target.view(), ValueView::Package(_)).then(|| Value::package(Symbol::intern(to)))
    }

    /// `Thread.run`: start a `Thread.new`-constructed thread, answering the
    /// invocant itself rather than a rebuilt copy.
    // Cost: O(1), plus the thread's start.
    pub(crate) fn thread_run_late(&mut self, target: &Value) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if class_name != crate::sym!("Thread") {
            return None;
        }
        let attrs = attributes.as_map().clone();
        Some(self.dispatch_thread_run(target, &attrs))
    }
}
