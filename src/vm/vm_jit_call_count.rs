//! A chunk's JIT call counter (`JitCodeState::calls`), shared by every thread
//! that runs the chunk.
//!
//! The counter holds [`JIT_CALLS_SETTLED`] once the chunk reached its final
//! tier. Several threads can enter the same chunk, so the sentinel can land
//! between one thread's check and its increment: a plain `fetch_add(1) + 1`
//! then read `u32::MAX` and overflowed (a debug-build panic, #21506), and the
//! wrapped `fetch_add` turned the settled counter back into 0 (a release
//! build re-counted and recompiled a settled chunk). [`count_call`] makes the
//! check and the increment one atomic step.

use std::sync::atomic::{AtomicU32, Ordering};

/// `JitCodeState::calls` once the chunk is in its final tier: no more counting.
pub(super) const JIT_CALLS_SETTLED: u32 = u32::MAX;

/// Count one call: the new count, or `None` when the counter is settled
/// (another thread moved the chunk to its final tier). A settled counter is
/// never changed, and a live one stops one short of the sentinel. The
/// compare-exchange retries only while other threads count the same chunk at
/// the same moment.
// Cost: O(1).
#[inline]
pub(super) fn count_call(calls: &AtomicU32) -> Option<u32> {
    count_calls(calls, 1)
}

/// [`count_call`] for `n` calls at once.
// Cost: O(1).
#[inline]
pub(super) fn count_calls(calls: &AtomicU32, n: u32) -> Option<u32> {
    let add = |c: u32| c.saturating_add(n).min(JIT_CALLS_SETTLED - 1);
    calls
        .try_update(Ordering::Relaxed, Ordering::Relaxed, |c| {
            (c != JIT_CALLS_SETTLED).then(|| add(c))
        })
        .ok()
        .map(add)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn counts_a_live_counter() {
        let c = AtomicU32::new(0);
        assert_eq!(count_call(&c), Some(1));
        assert_eq!(count_call(&c), Some(2));
        assert_eq!(c.load(Ordering::Relaxed), 2);
    }

    #[test]
    fn leaves_a_settled_counter_alone() {
        let c = AtomicU32::new(JIT_CALLS_SETTLED);
        assert_eq!(count_call(&c), None);
        assert_eq!(c.load(Ordering::Relaxed), JIT_CALLS_SETTLED);
    }

    #[test]
    fn a_live_counter_never_reaches_the_sentinel() {
        let c = AtomicU32::new(JIT_CALLS_SETTLED - 1);
        assert_eq!(count_call(&c), Some(JIT_CALLS_SETTLED - 1));
        assert_eq!(c.load(Ordering::Relaxed), JIT_CALLS_SETTLED - 1);
    }

    #[test]
    fn settling_while_threads_count_never_overflows() {
        let c = std::sync::Arc::new(AtomicU32::new(0));
        let workers: Vec<_> = (0..4)
            .map(|_| {
                let c = c.clone();
                std::thread::spawn(move || {
                    for _ in 0..10_000 {
                        let _ = count_call(&c);
                    }
                })
            })
            .collect();
        c.store(JIT_CALLS_SETTLED, Ordering::Relaxed);
        for w in workers {
            w.join().unwrap();
        }
        assert_eq!(c.load(Ordering::Relaxed), JIT_CALLS_SETTLED);
    }
}
