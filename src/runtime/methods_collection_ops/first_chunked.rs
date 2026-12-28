//! `.first` over an Array/List/Seq receiver without decomposing all of it (#9162).

use super::*;

impl Interpreter {

    /// `.first` over an Array/List/Seq receiver without decomposing all of it:
    /// the items are handed to the matcher in chunks of doubling size (from
    /// the end for `:end`), so a hit at index i decomposes O(i) elements and
    /// pays O(log i) matcher setups. A mutable array hands out its element
    /// CONTAINERS, so the matcher's topic aliases the element (`@a.first({
    /// $_ = 5 })` writes `@a`, as `.grep`/`.map` do); a List/Seq its items.
    /// Each chunk is copied out before the matcher runs, and the length is
    /// re-read per chunk, so a matcher that mutates the receiver is safe.
    // Cost: O(i + log i), i = elements scanned before the hit.
    pub(super) fn find_first_match_chunked(
        &mut self,
        target: &Value,
        func: Option<Value>,
        from_end: bool,
    ) -> Result<Option<(usize, Value)>, RuntimeError> {
        // A `Map`'s `.values` Seq holds the values, not containers, so a
        // matcher that assigns its topic dies as on an immutable List (#19839).
        let bare_values = holds_bare_items(target);
        let one_value = crate::vm::vm_multidim_level_read::is_core_scalar(target.descalarize());
        // A matcher that assigns the array wholesale leaves the scan on the
        // elements it held (#23222).
        let live = crate::vm::LiveItems::new(&crate::value::MapGrepItems::Live(target.clone()));
        let from = match self.light_first_front(func.as_ref(), target, &live, from_end)? {
            crate::vm::LightFirst::Done(found) => return Ok(found),
            crate::vm::LightFirst::From(position) => position,
        };
        self.find_first_match_chunked_from(target, &live, from, from_end, |interp, items, from_end, elements| {
            let source = crate::runtime::resolution_map_grep::FirstSource {
                bare_values,
                one_value,
                elements: Some(elements),
            };
            interp.find_first_match_over_items_in(func.clone(), items, from_end, &source)
        })
    }

    /// [`Interpreter::find_first_match_chunked`] with the per-chunk scan
    /// supplied by the caller. `from`: where the scan goes on, the index of
    /// the next element (from the end, one past it), `None` for all of it.
    /// `scan` answers the index of the hit within the chunk it is handed.
    // Cost: O(i + log i) plus the scans, i = elements scanned before the hit.
    fn find_first_match_chunked_from(
        &mut self,
        target: &Value,
        live: &crate::vm::LiveItems,
        from: Option<usize>,
        from_end: bool,
        mut scan: impl FnMut(&mut Self, &[Value], bool, (&Value, usize)) -> Result<Option<(usize, Value)>, RuntimeError>,
    ) -> Result<Option<(usize, Value)>, RuntimeError> {
        let as_cells = Self::promotable_array_len(target).is_some();
        let current_len = |t: &Value| {
            if as_cells {
                // Re-read per chunk under the node's stripe
                // (`promotable_array_len` takes it; ADR-0068 §16.1).
                Self::promotable_array_len(t).unwrap_or(0)
            } else {
                crate::runtime::utils::with_receiver_items(t, <[Value]>::len)
            }
        };
        let fetch = |t: &Value, lo: usize, hi: usize| -> Vec<Value> {
            if as_cells {
                (lo..hi).filter_map(|i| t.array_slot_ref(i, true)).collect()
            } else {
                crate::runtime::utils::with_receiver_items(t, |items| {
                    let n = items.len();
                    items[lo.min(n)..hi.min(n)].to_vec()
                })
            }
        };
        const FIRST_CHUNK: usize = 16;
        let mut chunk = FIRST_CHUNK;
        if from_end {
            let mut hi = current_len(&live.array_or(target)).min(from.unwrap_or(usize::MAX));
            while hi > 0 {
                let target = &live.array_or(target);
                let lo = hi.saturating_sub(chunk);
                let items = fetch(target, lo, hi);
                if let Some((i, v)) = scan(self, &items, true, (target, lo))? {
                    return Ok(Some((lo + i, v)));
                }
                hi = lo.min(current_len(&live.array_or(target)));
                chunk = chunk.saturating_mul(2);
            }
        } else {
            let mut lo = from.unwrap_or(0);
            loop {
                let target = &live.array_or(target);
                let len = current_len(target);
                if lo >= len {
                    break;
                }
                let hi = lo.saturating_add(chunk).min(len);
                let items = fetch(target, lo, hi);
                if let Some((i, v)) = scan(self, &items, false, (target, lo))? {
                    return Ok(Some((lo + i, v)));
                }
                lo = hi;
                chunk = chunk.saturating_mul(2);
            }
        }
        Ok(None)
    }
}

/// Whether an item of `target` that is no container was not in one either: a
/// List's, and a `Map`'s values. An Array hands out its element containers.
// Cost: O(1).
pub(crate) fn holds_bare_items(target: &Value) -> bool {
    match target.descalarize().view() {
        ValueView::Seq(body) => body.has_bare_values(),
        ValueView::Array(_, kind) => !kind.is_real_array(),
        _ => false,
    }
}

/// Whether `.first` can read `target`'s items in place (a List or a
/// reified Seq; a mutable Array goes through its element cells instead).
pub(crate) fn first_borrows(target: &Value) -> bool {
    matches!(
        target.descalarize().view(),
        ValueView::Array(..)
            | ValueView::Seq(_)
            | ValueView::HyperSeq(_)
            | ValueView::RaceSeq(_)
    )
}
