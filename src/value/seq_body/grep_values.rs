//! An `@`/`%` assignment of a not-yet-run array `.grep` that nothing else
//! can see (`my @e = @a.grep(* %% 2)`): the pull need not promote the matched
//! source slots to shared element cells, because the assignment copies the
//! values out and nobody else holds the Seq to read its containers.

use super::{MapGrepMode, SeqBody, SeqSource};

impl SeqBody {
    /// Turn a not-yet-pulled [`MapGrepMode::GrepArray`] body into a
    /// [`MapGrepMode::GrepArrayValues`] one, when `this` is the only handle
    /// on it: the caller (an `@`/`%` assignment) copies its elements' values,
    /// so no promoted cell could ever be observed. A body reached by any
    /// other handle (a second `Value`, or a `.list` / `.cache` view sharing
    /// its core) and every other source are left alone.
    // Cost: O(1), one lock.
    pub(crate) fn drop_grep_aliasing_if_unshared(this: &std::sync::Arc<Self>) {
        if std::sync::Arc::strong_count(this) != 1 || std::sync::Arc::strong_count(&this.core) != 1
        {
            return;
        }
        let mut state = this.lock_state();
        if let SeqSource::MapGrep { pos: 0, mode, .. } = &mut state.source
            && let MapGrepMode::GrepArray(src) = mode
        {
            *mode = MapGrepMode::GrepArrayValues(src.clone());
        }
    }
}
