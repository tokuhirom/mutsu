//! `.elems` on a `Seq` nothing has read yet, answered from its source's
//! count-only (#19499), as Rakudo's `Seq.elems` asks its iterator's
//! `count-only` instead of reifying: `%h.keys.elems` copies no key.

use super::{SeqBody, SeqSource};
use crate::value::Value;

impl SeqBody {
    /// The element count of a body still holding its unread
    /// [`SeqSource::Pure`] source, when the source knows it without pulling
    /// ([`crate::value::PureCursor::known_count`]). Marks the body cached, as
    /// any `.elems` does, so later reads keep working. `None`, and nothing
    /// changes, for every other body.
    // Cost: O(1), one lock.
    pub fn unread_known_count(&self) -> Option<Value> {
        if !self
            .core
            .pure_pending
            .load(std::sync::atomic::Ordering::Acquire)
        {
            return None;
        }
        let mut state = self.lock_state();
        let SeqSource::Pure(cursor) = &state.source else {
            return None;
        };
        if !self.live_generation().is_empty() {
            return None;
        }
        let count = cursor.known_count()?;
        state.cache_requested = true;
        Some(count)
    }
}
