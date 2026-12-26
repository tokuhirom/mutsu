//! `for @a.kv { @a.push(...) }`: a loop over a list made of an Array goes on
//! with the elements its body adds, as Rakudo's iterator over the live Array
//! does (#23277).
//!
//! Such a loop reads the whole list before its first iteration. Once it ran to
//! the end, the list is read on from there, and the loop resumes with what that
//! gave. A loop whose body adds nothing pays one look at the Array's length.

use super::vm_for_source_detach::ForSourceRegistration;
use super::*;
use crate::value::{PureCursor, SeqSource, live_lists};

/// The unread list a `for` loop began with, and the Array it reads.
pub(super) struct GrowingSource {
    source: SeqSource,
    array: Value,
    /// The length of `array` when `items_read` elements were read.
    seen_len: usize,
    /// How many elements of `source` were pulled from it.
    pulled: usize,
    /// Notices a wholesale assignment to `array` (#23201).
    live: ForSourceRegistration,
}

/// The number of elements `array` holds.
// Cost: O(1).
fn array_len(array: &Value) -> usize {
    // Another thread may be restructuring the Array (ADR-0068).
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
    match array.view() {
        ValueView::Array(items, _) => items.len(),
        _ => 0,
    }
}

impl GrowingSource {
    /// Watch `iterable` when it is an unread list over a live Array.
    // Cost: O(1).
    pub(super) fn watch(iterable: &Value) -> Option<Self> {
        let ValueView::Seq(body) = iterable.view() else {
            return None;
        };
        let mut source = SeqSource::Pure(PureCursor::List(body.unread_array_list()?));
        let array = live_lists::live_array(&mut source)?;
        let live = ForSourceRegistration::register(&array)?;
        Some(Self {
            source,
            seen_len: array_len(&array),
            pulled: 0,
            array,
            live,
        })
    }

    /// Add to `items`, all the loop has read, what the list gives after them.
    /// `false` when there is nothing more.
    // Cost: O(1) when the array did not grow; else O(m), m = the elements
    // added, plus O(n) the first time, n = `items`.
    pub(super) fn extend(&mut self, items: &mut Vec<Value>) -> bool {
        // The elements the loop began with are in another node now.
        if self.live.take_detached().is_some() {
            return false;
        }
        let len = array_len(&self.array);
        if len <= self.seen_len {
            return false;
        }
        self.seen_len = len;
        let SeqSource::Pure(PureCursor::List(list)) = &mut self.source else {
            return false;
        };
        while self.pulled < items.len() {
            if list.pull_one().is_none() {
                return false;
            }
            self.pulled += 1;
        }
        items.extend(std::iter::from_fn(|| list.pull_one()));
        let grew = items.len() > self.pulled;
        self.pulled = items.len();
        grew
    }
}
