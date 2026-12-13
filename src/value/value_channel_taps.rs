//! The taps of a `Channel.Supply`, as competing consumers of the channel queue.
//!
//! rakudo's `Channel.Supply` is an on-demand `supply { }` whose body, per tap,
//! drains the values already queued (at most as many as the queue held when
//! the tap started) and then polls one value per send notification, on the
//! scheduler the tap started under. Each tap is therefore one more consumer of
//! the queue, competing with `receive`/`poll` and with every other tap: a value
//! leaves the queue for exactly one of them, and a value sent before any tap
//! existed stays queued until one takes it (ADR-9900, ADR-21863).
//!
//! mutsu models a tap as its on-demand emitter attached here, plus the
//! notifier a send invokes for it. The runtime side
//! (`runtime::native_methods::channel_supply`) builds the notifier and does the
//! polling; this module keeps the bookkeeping atomic under the channel lock.

use super::*;

/// How a closed and drained channel ended, for completing its taps.
pub(crate) enum ChannelEnd {
    /// `close`: the taps are done.
    Done,
    /// `fail`: the taps quit with this reason.
    Quit(Value),
}

/// What one notification's poll found for a tap.
pub(crate) enum TapPoll {
    /// The tap was closed (or already completed): it takes nothing.
    Detached,
    /// The next queued value, now the tap's.
    Value(Value),
    /// Nothing queued; the channel can still produce values.
    Empty,
    /// The channel is closed and drained: the tap has been detached and is
    /// completed by the caller, exactly once.
    Ended(ChannelEnd),
}

impl SharedChannel {
    /// The channel state, locked. A lock poisoned by a panicking holder still
    /// guards consistent tap bookkeeping (no tap update spans a panic point),
    /// so it is recovered rather than propagated as a second panic.
    // Cost: O(1).
    fn tap_state(&self) -> std::sync::MutexGuard<'_, ChannelState> {
        let (lock, _) = &*self.inner;
        lock.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    /// Attach a tap's emitter as a consumer of this channel; returns the id
    /// that detaches it. The tap is not notified until it has a notifier
    /// ([`Self::set_tap_notifier`]) and is ready.
    // Cost: O(1).
    pub(crate) fn attach_tap(&self, emitter: Value) -> u64 {
        let mut state = self.tap_state();
        let id = state.next_tap_id;
        state.next_tap_id += 1;
        state.taps.push(ChannelTap {
            id,
            emitter,
            notifier: None,
            thread: std::thread::current().id(),
            ready: false,
        });
        id
    }

    /// Give tap `id` the callable each notification invokes for it.
    // Cost: O(t), t = attached taps.
    pub(crate) fn set_tap_notifier(&self, id: u64, notifier: Value) {
        let mut state = self.tap_state();
        if let Some(tap) = state.taps.iter_mut().find(|t| t.id == id) {
            tap.notifier = Some(notifier);
        }
    }

    /// The id the next attached tap will get: a `.tap` call notes it before
    /// it runs, to find the taps it attached.
    // Cost: O(1).
    pub(crate) fn next_tap_id(&self) -> u64 {
        self.tap_state().next_tap_id
    }

    /// A `.tap` call on this thread has finished registering: mark the taps
    /// this thread attached since `first_id` ready, and return each one's
    /// notifier with how many notifications it is owed. A value sent while the
    /// tap was being set up (its backlog loop included) notified nobody, so
    /// the tap is owed one poll per queued value, plus one that completes it
    /// on a channel that has ended. Taps another thread is still setting up
    /// are left alone.
    // Cost: O(t), t = attached taps.
    pub(crate) fn mark_taps_ready_since(&self, first_id: u64) -> Vec<(Value, usize)> {
        let mut state = self.tap_state();
        let me = std::thread::current().id();
        let owed = state.queue.len() + 1;
        let mut kicks = Vec::new();
        for tap in state.taps.iter_mut() {
            if tap.id >= first_id && tap.thread == me && !tap.ready {
                tap.ready = true;
                if let Some(n) = &tap.notifier {
                    kicks.push((n.clone(), owed));
                }
            }
        }
        kicks
    }

    /// Detach a tap (its `Tap` was closed). Values still queued stay for the
    /// remaining consumers.
    // Cost: O(t), t = attached taps.
    pub(crate) fn detach_tap(&self, id: u64) {
        self.tap_state().taps.retain(|t| t.id != id);
    }

    /// Whether any `Channel.Supply` tap is attached: without one, a value
    /// only has to be queued.
    // Cost: O(1).
    pub(crate) fn has_taps(&self) -> bool {
        !self.tap_state().taps.is_empty()
    }

    /// Every attached tap that has a notifier, in attach order, as
    /// `(emitter, notifier, marked ready)`.
    // Cost: O(t), t = attached taps.
    pub(crate) fn tap_notifiers(&self) -> Vec<(Value, Value, bool)> {
        let state = self.tap_state();
        state
            .taps
            .iter()
            .filter_map(|t| {
                t.notifier
                    .as_ref()
                    .map(|n| (t.emitter.clone(), n.clone(), t.ready))
            })
            .collect()
    }

    /// One notification's poll for tap `id`, atomic under the channel lock:
    /// a detached tap takes nothing (so a notification still queued when its
    /// `Tap` was closed never steals a value), a queued value becomes the
    /// tap's, and on a closed and drained channel the tap is detached and
    /// reported ended exactly once.
    // Cost: O(t), t = attached taps.
    pub(crate) fn poll_for_tap(&self, id: u64) -> TapPoll {
        let mut state = self.tap_state();
        let Some(pos) = state.taps.iter().position(|t| t.id == id) else {
            return TapPoll::Detached;
        };
        if let Some(value) = state.queue.pop_front() {
            Self::finish_if_drained(&mut state);
            return TapPoll::Value(value);
        }
        match Self::end_of(&state) {
            Some(end) => {
                state.taps.remove(pos);
                TapPoll::Ended(end)
            }
            None => TapPoll::Empty,
        }
    }

    /// How the channel ended, once it is closed *and* drained; `None` while it
    /// can still produce values.
    // Cost: O(1).
    pub(crate) fn end_state(&self) -> Option<ChannelEnd> {
        let state = self.tap_state();
        Self::end_of(&state)
    }

    fn end_of(state: &ChannelState) -> Option<ChannelEnd> {
        if !state.drained_closed {
            return None;
        }
        Some(match &state.failure {
            Some(reason) => ChannelEnd::Quit(reason.clone()),
            None => ChannelEnd::Done,
        })
    }
}
