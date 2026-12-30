//! Per-routine type feedback for the specializing tier (ADR-22739 D2).
//!
//! A [`SpecProfile`] lives in its chunk's JIT state. It counts the chunk's
//! entries; from [`RECORD_AFTER`] entries on it records, per feedback-bearing
//! op, the kinds of value the op saw (a method call's receiver, an
//! arithmetic or comparison op's operands, a call's result), until
//! [`SETTLE_AT`] entries, when it stops recording and keeps what it saw.
//!
//! The ADR places the side table per interpreter. It lives in the chunk
//! instead, written with relaxed atomics: the per-op cost of recording is then
//! one load of the chunk's state, with no per-interpreter table to find, and a
//! race between two threads recording the same op can only lose or mix an
//! observation, which costs a less precise specialization, never a wrong one
//! (every fact the compiler draws from it is guarded).

use std::sync::OnceLock;
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU32, AtomicU64, Ordering::Relaxed};

use crate::value::{Value, ValueView};

/// Entries before a chunk starts recording (ADR-22739 D2).
pub const RECORD_AFTER: u32 = 50;
/// Entries at which a chunk is hot enough to compile; recording stops here.
pub const SETTLE_AT: u32 = 200;
/// Entries a chunk records when one of its loops is hot: few, since every
/// iteration of the loop observes its ops.
pub const RECORD_WITH_HOT_LOOP: u32 = 4;

/// `MUTSU_SPEC_EAGER=1`: bodies are compiled from the second call on, for what
/// the first one observed, then lowered to native code two runs later, and a
/// running loop is compiled after its first iteration. Tests call a routine a
/// few times, so under the thresholds above they never reach a compiled body;
/// this mode runs them on one.
// Cost: O(1) after the first call.
#[inline]
pub fn eager() -> bool {
    static EAGER: OnceLock<bool> = OnceLock::new();
    *EAGER.get_or_init(|| std::env::var("MUTSU_SPEC_EAGER").is_ok_and(|v| v == "1"))
}

/// A recorded slot half that saw nothing yet.
pub const KIND_EMPTY: u32 = 0;
/// A slot that saw more than two kinds.
pub const KIND_MEGAMORPHIC: u32 = u32::MAX;
/// Built-in value kinds. A class instance is `KIND_INSTANCE | class id`, a
/// type object `KIND_TYPE | type id`.
pub const KIND_INT: u32 = 1;
pub const KIND_NUM: u32 = 2;
pub const KIND_STR: u32 = 3;
pub const KIND_BOOL: u32 = 4;
pub const KIND_ARRAY: u32 = 5;
pub const KIND_HASH: u32 = 6;
pub const KIND_RAT: u32 = 7;
pub const KIND_BIGINT: u32 = 8;
pub const KIND_NIL: u32 = 9;
pub const KIND_CODE: u32 = 10;
pub const KIND_PAIR: u32 = 11;
pub const KIND_OTHER: u32 = 12;
pub const KIND_INSTANCE: u32 = 0x8000_0000;
pub const KIND_TYPE: u32 = 0x4000_0000;
const ID_MASK: u32 = 0x3fff_ffff;

// State 0 (the default) counts entries without recording.
const STATE_RECORDING: u8 = 1;
const STATE_SETTLED: u8 = 2;

/// The kind word of `v` (see the `KIND_*` constants). A class or type id
/// too large for the word's 30 id bits reads as [`KIND_OTHER`].
// Cost: O(1).
pub fn observed_kind(v: &Value) -> u32 {
    let tagged = |tag: u32, id: u32| {
        if id & !ID_MASK == 0 {
            tag | id
        } else {
            KIND_OTHER
        }
    };
    // A lazy Match answers its class from its node: the general view would
    // materialize its whole capture tree (~5k Ir per grammar action call).
    if let Some(class) = v.match_lazy_class_sym() {
        return tagged(KIND_INSTANCE, class.id());
    }
    match v.view() {
        ValueView::Int(_) => KIND_INT,
        ValueView::BigInt(_) => KIND_BIGINT,
        ValueView::Num(_) => KIND_NUM,
        ValueView::Str(_) => KIND_STR,
        ValueView::Bool(_) => KIND_BOOL,
        ValueView::Rat(..) => KIND_RAT,
        ValueView::Array(..) => KIND_ARRAY,
        ValueView::Hash(_) => KIND_HASH,
        ValueView::Nil => KIND_NIL,
        ValueView::Sub(_) | ValueView::Routine { .. } => KIND_CODE,
        ValueView::Pair(..) | ValueView::ValuePair(..) => KIND_PAIR,
        ValueView::Instance { class_name, .. } => tagged(KIND_INSTANCE, class_name.id()),
        ValueView::Package(name) => tagged(KIND_TYPE, name.id()),
        _ => KIND_OTHER,
    }
}

/// Merge the kind `k` into a slot word holding up to two kinds (low and high
/// halves); a third distinct kind makes the slot megamorphic.
// Cost: O(1).
pub fn merge_kind(word: u64, k: u32) -> u64 {
    let lo = word as u32;
    let hi = (word >> 32) as u32;
    if lo == KIND_MEGAMORPHIC || lo == k || hi == k {
        word
    } else if lo == KIND_EMPTY {
        u64::from(k)
    } else if hi == KIND_EMPTY {
        u64::from(lo) | (u64::from(k) << 32)
    } else {
        u64::from(KIND_MEGAMORPHIC)
    }
}

/// The kinds a slot word holds: `None` when megamorphic, else up to two.
// Cost: O(1).
pub fn slot_kinds(word: u64) -> Option<[u32; 2]> {
    let lo = word as u32;
    (lo != KIND_MEGAMORPHIC).then_some([lo, (word >> 32) as u32])
}

/// A threshold [`SpecProfile::note_entry`] crossed.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Crossed {
    /// The chunk started recording.
    Recording,
    /// The chunk stopped recording: it is hot enough to compile.
    Settled,
}

/// One chunk's entry counter and feedback slots.
#[derive(Debug, Default)]
pub struct SpecProfile {
    entries: AtomicU32,
    state: AtomicU8,
    /// A loop of the chunk ran often enough to compile on its own.
    hot_loop: AtomicBool,
    /// Two slot words per op (`2 * ip` and `2 * ip + 1`: the op's first and
    /// second observed value), allocated when recording starts.
    slots: OnceLock<Box<[AtomicU64]>>,
}

impl SpecProfile {
    /// Count one entry into the chunk of `ops` ops; starts recording at
    /// [`RECORD_AFTER`] and settles at [`SETTLE_AT`]. A plain load and store,
    /// not a read-modify-write: a lost count between racing threads only
    /// delays the thresholds.
    /// A chunk with a hot loop ([`Self::note_hot_loop`]) starts recording at
    /// its next entry and settles [`RECORD_WITH_HOT_LOOP`] entries later.
    /// Returns the threshold this entry crossed, if any.
    // Cost: O(1); O(n) once, n = ops, when recording starts.
    #[inline]
    pub fn note_entry(&self, ops: usize) -> Option<Crossed> {
        let state = self.state.load(Relaxed);
        if state == STATE_SETTLED {
            return None;
        }
        let mut n = self.entries.load(Relaxed).saturating_add(1);
        if eager() {
            n = if state == STATE_RECORDING {
                SETTLE_AT
            } else {
                RECORD_AFTER
            };
        }
        if self.hot_loop.load(Relaxed) {
            n = n.max(if state == STATE_RECORDING {
                SETTLE_AT - RECORD_WITH_HOT_LOOP
            } else {
                RECORD_AFTER
            });
        }
        self.entries.store(n, Relaxed);
        if n == RECORD_AFTER {
            self.slots
                .get_or_init(|| (0..2 * ops).map(|_| AtomicU64::new(0)).collect());
            self.state.store(STATE_RECORDING, Relaxed);
            Some(Crossed::Recording)
        } else if n >= SETTLE_AT {
            self.state.store(STATE_SETTLED, Relaxed);
            Some(Crossed::Settled)
        } else {
            None
        }
    }

    /// A loop of the chunk is hot: the chunk itself is worth compiling after
    /// a few more entries, however seldom it is entered.
    // Cost: O(1).
    pub fn note_hot_loop(&self) {
        self.hot_loop.store(true, Relaxed);
    }

    /// Whether the chunk is in its recording window.
    // Cost: O(1).
    #[inline(always)]
    pub fn recording(&self) -> bool {
        self.state.load(Relaxed) == STATE_RECORDING
    }

    /// Whether the chunk has reached [`SETTLE_AT`] entries, or one in the
    /// [`eager`] mode.
    // Cost: O(1).
    #[inline]
    pub fn settled(&self) -> bool {
        match self.state.load(Relaxed) {
            STATE_SETTLED => true,
            STATE_RECORDING => eager(),
            _ => false,
        }
    }

    /// Entries counted so far (saturating at [`SETTLE_AT`]).
    // Cost: O(1).
    pub fn entries(&self) -> u32 {
        self.entries.load(Relaxed)
    }

    /// Record `v` as operand `which` (0 or 1) of the op at `ip`.
    // Cost: O(1).
    pub fn record(&self, ip: usize, which: usize, v: &Value) {
        if let Some(slot) = self.slots.get().and_then(|s| s.get(2 * ip + which)) {
            let old = slot.load(Relaxed);
            let new = merge_kind(old, observed_kind(v));
            if new != old {
                slot.store(new, Relaxed);
            }
        }
    }

    /// The kinds operand `which` of the op at `ip` saw: `None` when nothing
    /// was recorded there or it is megamorphic.
    // Cost: O(1).
    pub fn kinds_at(&self, ip: usize, which: usize) -> Option<[u32; 2]> {
        let word = self.slots.get()?.get(2 * ip + which)?.load(Relaxed);
        (word != 0).then_some(word).and_then(slot_kinds)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn merge_keeps_two_kinds_then_goes_megamorphic() {
        let w = merge_kind(0, KIND_INT);
        assert_eq!(slot_kinds(w), Some([KIND_INT, KIND_EMPTY]));
        assert_eq!(merge_kind(w, KIND_INT), w);
        let w = merge_kind(w, KIND_NUM);
        assert_eq!(slot_kinds(w), Some([KIND_INT, KIND_NUM]));
        assert_eq!(merge_kind(w, KIND_NUM), w);
        let w = merge_kind(w, KIND_STR);
        assert_eq!(slot_kinds(w), None);
        assert_eq!(merge_kind(w, KIND_INT), w);
    }

    #[test]
    fn profile_records_only_in_its_window() {
        let p = SpecProfile::default();
        let v = Value::int(3);
        for _ in 1..RECORD_AFTER {
            p.note_entry(4);
            p.record(1, 0, &v);
        }
        assert!(!p.recording());
        assert_eq!(p.kinds_at(1, 0), None);
        p.note_entry(4);
        assert!(p.recording());
        p.record(1, 0, &v);
        p.record(1, 1, &Value::NIL);
        assert_eq!(p.kinds_at(1, 0), Some([KIND_INT, KIND_EMPTY]));
        assert_eq!(p.kinds_at(1, 1), Some([KIND_NIL, KIND_EMPTY]));
        while !p.settled() {
            p.note_entry(4);
        }
        assert!(!p.recording());
        assert_eq!(p.kinds_at(1, 0), Some([KIND_INT, KIND_EMPTY]));
    }

    #[test]
    fn a_hot_loop_settles_the_chunk_after_a_few_entries() {
        let p = SpecProfile::default();
        p.note_entry(4);
        p.note_hot_loop();
        assert_eq!(p.note_entry(4), Some(Crossed::Recording));
        p.record(1, 0, &Value::int(3));
        let more = (1..).find(|_| p.note_entry(4) == Some(Crossed::Settled));
        assert_eq!(more, Some(RECORD_WITH_HOT_LOOP + 1));
        assert_eq!(p.kinds_at(1, 0), Some([KIND_INT, KIND_EMPTY]));
    }

    #[test]
    fn a_hot_loop_late_in_the_window_does_not_go_back() {
        let p = SpecProfile::default();
        for _ in 1..SETTLE_AT - 1 {
            p.note_entry(4);
        }
        p.note_hot_loop();
        assert_eq!(p.note_entry(4), None);
        assert_eq!(p.note_entry(4), Some(Crossed::Settled));
    }
}
