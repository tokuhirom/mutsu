//! An `@`/`%` assignment of a not-yet-run array `.grep` that nothing else
//! can see (`my @e = @a.grep(* %% 2)`): the pull need not promote the matched
//! source slots to shared element cells, because the assignment copies the
//! values out and nobody else holds the Seq to read its containers.

use super::{MapGrepMode, SeqBody, SeqSource};

impl SeqBody {
    /// Turn a not-yet-pulled [`MapGrepMode::GrepArray`] body into a
    /// [`MapGrepMode::GrepArrayValues`] one. The caller must hold the only
    /// reference to the body and copy its elements' values (an `@`/`%`
    /// assignment), so no promoted cell could ever be observed. Any other
    /// body is left alone.
    // Cost: O(1), one lock.
    pub(crate) fn drop_grep_aliasing(&self) {
        let mut state = self.lock_state();
        if let SeqSource::MapGrep { pos: 0, mode, .. } = &mut state.source
            && let MapGrepMode::GrepArray(src) = mode
        {
            *mode = MapGrepMode::GrepArrayValues(src.clone());
        }
    }
}
