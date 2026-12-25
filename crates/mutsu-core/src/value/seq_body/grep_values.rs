//! What an assignment that alone holds a not-yet-run `.map`/`.grep` spares it.
//!
//! An `@`/`%` assignment of a not-yet-run array `.grep` that nothing else
//! can see (`my @e = @a.grep(* %% 2)`): the pull need not promote the matched
//! source slots to shared element cells, because the assignment copies the
//! values out and nobody else holds the Seq to read its containers.

use crate::value::{Value, ValueRepr, ValueView};

use super::{MapGrepMode, SeqBody, SeqSource};

impl SeqBody {
    /// Whether anything but the caller's handle can still reach this body: a
    /// second `Value`, or a `.list` / `.cache` view sharing its core.
    // Cost: O(1), no lock.
    pub fn is_shared(this: &std::sync::Arc<Self>) -> bool {
        std::sync::Arc::strong_count(this) != 1 || std::sync::Arc::strong_count(&this.core) != 1
    }

    /// Turn a not-yet-pulled [`MapGrepMode::GrepArray`] body into a
    /// [`MapGrepMode::GrepArrayValues`] one, when `this` is the only handle
    /// on it: the caller (an `@`/`%` assignment) copies its elements' values,
    /// so no promoted cell could ever be observed. A body reached by any
    /// other handle (a second `Value`, or a `.list` / `.cache` view sharing
    /// its core) and every other source are left alone.
    // Cost: O(1), one lock.
    pub fn drop_grep_aliasing_if_unshared(this: &std::sync::Arc<Self>) {
        if Self::is_shared(this) {
            return;
        }
        let mut state = this.lock_state();
        if let SeqSource::MapGrep { pos: 0, mode, .. } = &mut state.source
            && let MapGrepMode::GrepArray(src) = mode
        {
            *mode = MapGrepMode::GrepArrayValues(src.clone());
        }
    }

    /// The same for the Pairs of a `.map` a hash is filled from
    /// (`%h = @l.map({ $_[0] => $_ })`): the hash stores each Pair's value in
    /// an element of its own and drops the Pair, so nobody could reach the
    /// container a Pair takes its value in (#23857).
    // Cost: O(1), one lock.
    pub fn copy_pair_values_if_unshared(this: &std::sync::Arc<Self>) {
        if Self::is_shared(this) {
            return;
        }
        if let SeqSource::MapGrep { plan, .. } = &mut this.lock_state().source {
            plan.pair_values_copied = true;
        }
    }

    /// The elements this body holds: moved out when `this` is the only handle
    /// on it, copied otherwise. A weak handle (`SeqBody::life`, a live-list
    /// entry) does not count: it finds the body gone, as after any last drop.
    // Cost: O(1) for a body held alone, O(n) otherwise, n = elements; plus the
    // whole pull of a `Pure` body still to be read.
    fn into_elements(this: std::sync::Arc<Self>) -> Vec<Value> {
        this.settle_pure_source();
        let core = match std::sync::Arc::try_unwrap(this) {
            Ok(body) => body.core,
            Err(this) => return this.to_vec(),
        };
        match std::sync::Arc::try_unwrap(core) {
            Ok(mut core) => core
                .gens
                .take_only()
                .unwrap_or_else(|| core.gens.live().to_vec()),
            Err(core) => core.gens.live().to_vec(),
        }
    }
}

impl Value {
    /// The elements of a `Seq` whose last reader the caller is: moved out when
    /// nothing else holds the Seq, copied otherwise. `self` comes back when it
    /// is not a `Seq`. A copy dropped while the Seq still holds the elements
    /// makes each of them a cycle-collection candidate (#23857).
    // Cost: O(1) for a Seq held alone, O(n) otherwise, n = elements.
    pub fn into_seq_elements(self) -> Result<Vec<Value>, Value> {
        if !matches!(self.view(), ValueView::Seq(_)) {
            return Err(self);
        }
        match self.into_repr() {
            ValueRepr::Seq(body) => Ok(SeqBody::into_elements(body)),
            other => Err(Value::from_repr(other)),
        }
    }
}
