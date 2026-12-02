//! Reifying an `@` array's lazy tail (ADR-19760 D2).
//!
//! An `Array` assigned a lazy source keeps its reified prefix in `items` and
//! the source in `ArrayData::lazy_tail`. Pulling from the source runs user
//! code (a `gather` body, a `map` callback, a sequence generator), so only the
//! VM layer reifies, here, at one primitive. The array node is never borrowed
//! while the source runs: the tail is read, the source is pulled, and the new
//! elements are appended afterwards, so the user code may read or write the
//! same array.

use super::*;
use crate::value::LazyList;

impl Interpreter {
    /// Reify `array` (an `@` array value) until it holds at least `n`
    /// elements, or its source runs out. A source that runs out leaves the
    /// array eager. A value that is not an array, or an array with no lazy
    /// tail, is left as it is.
    // Cost: O(k) to append the k new elements, plus what producing them costs.
    pub(crate) fn reify_array_to(&mut self, array: &Value, n: usize) -> Result<(), RuntimeError> {
        let Some((source, pulled, missing)) = Self::lazy_tail_request(array, Some(n)) else {
            return Ok(());
        };
        let ValueView::LazyList(list) = source.view() else {
            return Ok(());
        };
        let wanted = pulled.saturating_add(missing);
        let fresh = self.lazy_source_window(&list, pulled, wanted)?;
        let exhausted = pulled + fresh.len() < wanted;
        let fresh = self.array_store_elements(fresh);
        Self::append_from_lazy_tail(array, pulled, fresh, exhausted);
        Ok(())
    }

    /// Reify all of `array`. The caller has checked the source is finite: an
    /// infinite one never returns, as in rakudo.
    // Cost: O(m) to append the m remaining elements, plus what producing them
    // costs.
    pub(crate) fn reify_array_all(&mut self, array: &Value) -> Result<(), RuntimeError> {
        let Some((source, pulled, _)) = Self::lazy_tail_request(array, None) else {
            return Ok(());
        };
        let ValueView::LazyList(list) = source.view() else {
            return Ok(());
        };
        let all = self.force_lazy_list_vm(&list)?;
        let fresh = all.get(pulled..).map(<[Value]>::to_vec).unwrap_or_default();
        let fresh = self.array_store_elements(fresh);
        Self::append_from_lazy_tail(array, pulled, fresh, true);
        Ok(())
    }

    /// Reify a lazy-tailed array (or a container holding one) far enough for
    /// a positional subscript `index` to read from `items`. An index with no
    /// finite bound (`*-1`, a lazy index list) reifies the whole array, as
    /// the subscript of an array-context `LazyList` forces it.
    // Cost: O(1) for an array without a tail; otherwise as `reify_array_to` /
    // `reify_array_all`, plus O(k) to bound a k-leaf index list.
    pub(crate) fn reify_array_for_index(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Result<(), RuntimeError> {
        let array = match target.view() {
            ValueView::ContainerRef(_) => target.deref_container(),
            _ => target.clone(),
        };
        if !array.with_array_inplace(|data, _| data.is_lazy()).unwrap_or(false) {
            return Ok(());
        }
        match Self::index_list_needed(index) {
            Some(n) => self.reify_array_to(&array, n),
            None => self.reify_array_all(&array),
        }
    }

    /// The array's tail source, how many elements it has pulled, and how many
    /// more elements reaching `n` takes; `None` when there is nothing to pull.
    // Cost: O(1).
    fn lazy_tail_request(array: &Value, n: Option<usize>) -> Option<(Value, usize, usize)> {
        array
            .with_array_inplace(|data, _| {
                let tail = data.lazy_tail.as_deref()?;
                let missing = match n {
                    Some(n) => n.checked_sub(data.len()).filter(|m| *m > 0)?,
                    None => usize::MAX,
                };
                Some((tail.source.clone(), tail.pulled, missing))
            })
            .flatten()
    }

    /// Elements `from..needed` of a lazy source, pulled as little as its kind
    /// allows (the same dispatch as `force_lazy_list_for_index`).
    // Cost: O(needed - from) for the copy, plus what producing them costs; a
    // source with no incremental pull is forced whole.
    fn lazy_source_window(
        &mut self,
        list: &LazyList,
        from: usize,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        let prefix = if list.scan_spec.is_some() {
            self.force_scan_lazy_list(list, needed)?
        } else if list.coroutine.is_some()
            || list.lazy_pipe.is_some()
            || list.sequence_spec.is_some()
            || list.closure_seq.is_some()
            || list.cat_pull.is_some()
        {
            return self.force_lazy_list_vm_window(list, from, needed);
        } else {
            self.force_lazy_list_vm(list)?
        };
        let end = needed.min(prefix.len());
        Ok(prefix.get(from..end).map(<[Value]>::to_vec).unwrap_or_default())
    }

    /// The element store of an `Array` applied to elements pulled from its
    /// tail: a `Nil` decays to the element default and each element is
    /// itemized (ADR-0040), as every other array store does. The source hands
    /// out bare values: it is a `Seq`'s source too.
    // Cost: O(k), k = elements.
    fn array_store_elements(&mut self, fresh: Vec<Value>) -> Vec<Value> {
        Self::itemize_lazy_array_elements(self.decay_nil_vec_elements(fresh))
    }

    /// Append `fresh`, pulled from the tail after its first `pulled`
    /// elements, unless the user code that produced them already replaced or
    /// advanced the tail. `exhausted` drops the tail.
    // Cost: O(k), k = fresh elements.
    fn append_from_lazy_tail(array: &Value, pulled: usize, fresh: Vec<Value>, exhausted: bool) {
        array.with_array_inplace(|data, _| {
            if data.lazy_tail.as_ref().is_none_or(|tail| tail.pulled != pulled) {
                return;
            }
            let taken = fresh.len();
            data.extend(fresh);
            match (&mut data.lazy_tail, exhausted) {
                (tail, true) => *tail = None,
                (Some(tail), false) => tail.pulled = pulled + taken,
                (None, false) => {}
            }
        });
    }
}
