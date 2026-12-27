//! Work that only pays off in a program that runs for a while.
//!
//! The `mutsu` binary asks for it with [`when_long_running`]. Nothing watches
//! the clock: the places that are slow anyway and that a busy program keeps
//! reaching (a native compilation, a cycle collection) call [`note_slow_step`],
//! and the first one after the given time starts the work. A program that never
//! gets there pays one load per slow step, and no thread (#19197).

use std::sync::OnceLock;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::{Duration, Instant};

struct Watch {
    start: Instant,
    after: Duration,
    work: fn(Instant),
}

static WATCH: OnceLock<Watch> = OnceLock::new();

/// Whether `WATCH` is set and its work not started.
static WAITING: AtomicBool = AtomicBool::new(false);

/// Call `work` with the present time as its argument, once, from the first slow
/// step that ends later than `after` from now. It runs on whichever thread took
/// that step, so it must be short. Only the first request of a process counts.
// Cost: O(1).
pub fn when_long_running(after: Duration, work: fn(Instant)) {
    let start = Instant::now();
    if WATCH.set(Watch { start, after, work }).is_ok() {
        WAITING.store(true, Ordering::Release);
    }
}

/// A slow step of the program just ended.
// Cost: O(1).
#[inline]
pub fn note_slow_step() {
    if WAITING.load(Ordering::Acquire) {
        start_if_due();
    }
}

#[cold]
fn start_if_due() {
    if let Some(watch) = WATCH.get()
        && watch.start.elapsed() >= watch.after
        && WAITING.swap(false, Ordering::AcqRel)
    {
        (watch.work)(watch.start);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::AtomicUsize;

    #[test]
    fn the_work_starts_once_and_not_early() {
        static RUNS: AtomicUsize = AtomicUsize::new(0);
        const AFTER: Duration = Duration::from_millis(50);
        let before = Instant::now();
        when_long_running(AFTER, |start| {
            assert!(start.elapsed() >= AFTER);
            RUNS.fetch_add(1, Ordering::Relaxed);
        });
        note_slow_step();
        if before.elapsed() < AFTER {
            assert_eq!(RUNS.load(Ordering::Relaxed), 0);
        }
        std::thread::sleep(AFTER);
        note_slow_step();
        note_slow_step();
        assert_eq!(RUNS.load(Ordering::Relaxed), 1);
    }
}
