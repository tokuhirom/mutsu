//! Which of the process-wide compile latches one compile set.
//!
//! The latches are monotonic and global, so once any program text has set one,
//! its value no longer says whether *this* compile would have. The compiled
//! bytecode cache stores a module's latches for later processes (ADR-11756
//! §2.2) and needs exactly that: storing the global value would hand what the
//! importing program did to every later program that loads the module (#23104).

use super::{
    CALLER_FRAME_READ_SEEN, CALLFRAME_SEEN, DEEP_CALLER_READ_SEEN, DISPATCHER_SEEN,
    NON_EVAL_REFLECTIVE_SEEN, REFLECTIVE_NAME_ACCESS_SEEN,
};
use std::cell::Cell;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};

/// How many of the two latches for code that reads another frame's lexicals
/// by name (`NON_EVAL_REFLECTIVE_SEEN`, `CALLER_FRAME_READ_SEEN`) are set.
static FRAME_NAME_READERS: AtomicU64 = AtomicU64::new(0);

/// A count that moves when code that reads another frame's lexicals by name
/// is compiled for the first time: an answer kept on the ground that no such
/// code exists is keyed on it.
// Cost: O(1), one atomic load.
#[inline]
pub fn frame_name_reader_generation() -> u64 {
    FRAME_NAME_READERS.load(Ordering::Relaxed)
}

/// The latches a compile sets, as a module's cache entry records them.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct CompileLatchSet {
    pub reflective_name_access: bool,
    pub non_eval_reflective: bool,
    pub caller_frame_read: bool,
    pub deep_caller_read: bool,
    pub dispatcher: bool,
    pub callframe: bool,
}

thread_local! {
    /// What the recorded compile on this thread has set so far.
    static RECORDING: Cell<Option<CompileLatchSet>> = const { Cell::new(None) };
}

/// One of the latches in [`CompileLatchSet`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum CompileLatch {
    ReflectiveNameAccess,
    NonEvalReflective,
    CallerFrameRead,
    DeepCallerRead,
    Dispatcher,
    Callframe,
}

impl CompileLatch {
    /// Set the process-wide latch, and note it for the recording, if any.
    // Cost: O(1).
    pub(super) fn set(self) {
        if !self.flag().swap(true, Ordering::Relaxed)
            && matches!(self, Self::NonEvalReflective | Self::CallerFrameRead)
        {
            FRAME_NAME_READERS.fetch_add(1, Ordering::Relaxed);
            crate::spec_gate::note_change();
        }
        RECORDING.with(|r| {
            if let Some(mut set) = r.get() {
                *self.field(&mut set) = true;
                r.set(Some(set));
            }
        });
    }

    fn flag(self) -> &'static AtomicBool {
        match self {
            Self::ReflectiveNameAccess => &REFLECTIVE_NAME_ACCESS_SEEN,
            Self::NonEvalReflective => &NON_EVAL_REFLECTIVE_SEEN,
            Self::CallerFrameRead => &CALLER_FRAME_READ_SEEN,
            Self::DeepCallerRead => &DEEP_CALLER_READ_SEEN,
            Self::Dispatcher => &DISPATCHER_SEEN,
            Self::Callframe => &CALLFRAME_SEEN,
        }
    }

    fn field(self, set: &mut CompileLatchSet) -> &mut bool {
        match self {
            Self::ReflectiveNameAccess => &mut set.reflective_name_access,
            Self::NonEvalReflective => &mut set.non_eval_reflective,
            Self::CallerFrameRead => &mut set.caller_frame_read,
            Self::DeepCallerRead => &mut set.deep_caller_read,
            Self::Dispatcher => &mut set.dispatcher,
            Self::Callframe => &mut set.callframe,
        }
    }
}

/// Whether the dispatcher latch needs no further look: it is set, and no
/// recording has yet to learn that this compile sets it too.
// Cost: O(1).
#[inline]
pub(super) fn dispatcher_settled() -> bool {
    DISPATCHER_SEEN.load(Ordering::Relaxed)
        && RECORDING.with(|r| r.get().is_none_or(|set| set.dispatcher))
}

/// Run `compile`, and answer the latches it set along with its result.
///
/// A recording inside another one adds what it set to the outer one.
// Cost: that of `compile`.
pub fn record_compile_latches<T>(compile: impl FnOnce() -> T) -> (T, CompileLatchSet) {
    /// Puts the outer recording back, also when `compile` unwinds.
    struct Outer(Option<CompileLatchSet>);
    impl Drop for Outer {
        fn drop(&mut self) {
            RECORDING.with(|r| r.set(self.0));
        }
    }
    let mut outer = Outer(RECORDING.with(|r| r.replace(Some(CompileLatchSet::default()))));
    let result = compile();
    let set = RECORDING.with(Cell::get).unwrap_or_default();
    if let Some(outer) = &mut outer.0 {
        outer.reflective_name_access |= set.reflective_name_access;
        outer.non_eval_reflective |= set.non_eval_reflective;
        outer.caller_frame_read |= set.caller_frame_read;
        outer.deep_caller_read |= set.deep_caller_read;
        outer.dispatcher |= set.dispatcher;
        outer.callframe |= set.callframe;
    }
    (result, set)
}

/// Set the latches a cached compile set: what a load served from the
/// compiled-bytecode cache replays (ADR-11756 §2.2).
// Cost: O(1).
pub fn replay_compile_latches(set: CompileLatchSet) {
    for (on, latch) in [
        (
            set.reflective_name_access,
            CompileLatch::ReflectiveNameAccess,
        ),
        (set.non_eval_reflective, CompileLatch::NonEvalReflective),
        (set.caller_frame_read, CompileLatch::CallerFrameRead),
        (set.deep_caller_read, CompileLatch::DeepCallerRead),
        (set.dispatcher, CompileLatch::Dispatcher),
        (set.callframe, CompileLatch::Callframe),
    ] {
        if on {
            latch.set();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_recording_holds_only_what_its_own_compile_set() {
        CompileLatch::Dispatcher.set();
        CompileLatch::Callframe.set();
        let ((), none) = record_compile_latches(|| ());
        assert_eq!(none, CompileLatchSet::default());
        let ((), again) =
            record_compile_latches(|| super::super::note_dispatcher_mention("nextsame"));
        assert!(again.dispatcher && !again.callframe);
    }

    #[test]
    fn an_inner_recording_adds_to_the_outer_one() {
        let (inner, outer) = record_compile_latches(|| {
            CompileLatch::Callframe.set();
            record_compile_latches(|| CompileLatch::DeepCallerRead.set()).1
        });
        assert!(inner.deep_caller_read && !inner.callframe);
        assert!(outer.deep_caller_read && outer.callframe);
    }
}
