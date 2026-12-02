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
        Self::append_from_lazy_tail(array, pulled, fresh, true);
        Ok(())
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
