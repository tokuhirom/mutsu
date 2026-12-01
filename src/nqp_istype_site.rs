//! `nqp::istype(EXPR, Type)` with a constant type operand: a per-site inline
//! cache in front of the type-check memo.
//!
//! A type dispatcher written in nqp asks a chain of these of every value it
//! sees: JSON::Fast's `jsonify` runs up to fifteen in a row per value it
//! writes, each against a type object the compiler already folded to a
//! constant. The general op re-derived the same answer every time: the
//! `NqpOp` arm's bookkeeping, the operand probes, then the type-check memo
//! (`type_object_accepts_resolved`: the receiver's memo key, the type name's
//! shape test and a hash probe of a three-part key) -- ~360 instructions for
//! a check whose answer, for a built-in scalar or a plain container, is one
//! bit per (receiver kind, type).
//!
//! The site keeps a few such bits. It never decides an answer itself: an
//! entry is a copy of the memo's own entry, taken right after the general
//! path answered, and only when the memo now holds that very key with that
//! answer. It is valid for the registry write generation the memo entry was
//! valid for, so whatever drops the memo entry (any registry write) also
//! retires the copy. Generations are process-wide unique
//! (`registry_gen::next_generation`), so an entry one interpreter took is
//! never mistaken for another's state, exactly as for
//! [`ClassOperandSite`](crate::trir::class_operand::ClassOperandSite).
//!
//! Receivers the memo keys by built-in kind only (`builtin_scalar_kind`,
//! `builtin_container_kind`) are served: a user-class instance, a type object,
//! a `VarRef` or `Proxy` operand and everything else take the general op.

use crate::symbol::Symbol;
use crate::value::Value;
use std::sync::atomic::{AtomicU32, AtomicU64, Ordering, fence};

/// Cached answers per site. A dispatcher's site sees a handful of receiver
/// kinds (`Str`, `Int`, `Hash`, an itemized `Array`, ...).
const WAYS: usize = 4;

/// One `nqp::istype` site whose type operand is a constant type object.
#[derive(Debug)]
pub(crate) struct NqpIsTypeSite {
    /// The type operand, as the compiler folded it (a `Package`).
    pub(crate) ty: Value,
    /// The type object's name: the memo's type key.
    pub(crate) type_name: Symbol,
    cache: SiteCache,
}

/// The site's ways, read without a lock: a hit is a handful of loads.
///
/// A way is two words, the registry write generation and the packed
/// `(receiver kind, answer)`, so a reader could see one way's halves from two
/// different writes. A sequence counter rules that out (a seqlock built from
/// atomics only): a writer makes it odd, stores the words, and makes it even
/// again; a reader takes the counter before and after its loads and keeps an
/// answer only when both reads saw the same even value. A writer that finds
/// the counter odd, or loses the race to make it odd, skips its store -- the
/// cache is only a copy of the memo, so a skipped store costs a later miss,
/// never a wrong answer.
#[derive(Debug, Default)]
struct SiteCache {
    /// Even when no write is in flight; `seq / 2` counts the writes, and picks
    /// the way the next write replaces.
    seq: AtomicU32,
    /// Registry write generation each way's answer is valid for.
    generations: [AtomicU64; WAYS],
    /// `kind.raw() << 2 | answer << 1 | 1`; 0 is an empty way.
    entries: [AtomicU64; WAYS],
}

/// A way's packed `(receiver kind, answer)` word.
// Cost: O(1).
fn pack(kind: Symbol, answer: bool) -> u64 {
    (u64::from(kind.raw()) << 2) | (u64::from(answer) << 1) | 1
}

impl NqpIsTypeSite {
    /// A site for the type object `type_name`.
    pub(crate) fn new(type_name: Symbol) -> Self {
        Self {
            ty: Value::package(type_name),
            type_name,
            cache: SiteCache::default(),
        }
    }

    /// The remembered answer for receiver kind `kind` under `generation`.
    // Cost: O(WAYS), WAYS = 4.
    #[inline]
    pub(crate) fn cached(&self, generation: u64, kind: Symbol) -> Option<bool> {
        let cache = &self.cache;
        let before = cache.seq.load(Ordering::Acquire);
        if before & 1 != 0 {
            return None;
        }
        let want = pack(kind, false);
        let mut answer = None;
        for i in 0..WAYS {
            let entry = cache.entries[i].load(Ordering::Relaxed);
            if entry & !2 == want && cache.generations[i].load(Ordering::Relaxed) == generation {
                answer = Some(entry & 2 != 0);
                break;
            }
        }
        fence(Ordering::Acquire);
        if cache.seq.load(Ordering::Relaxed) != before {
            return None;
        }
        answer
    }

    /// Remember `answer` for `kind` under `generation`, replacing the oldest
    /// way. Skipped when another write is in flight.
    // Cost: O(1).
    pub(crate) fn remember(&self, generation: u64, kind: Symbol, answer: bool) {
        let cache = &self.cache;
        let seq = cache.seq.load(Ordering::Relaxed);
        if seq & 1 != 0
            || cache
                .seq
                .compare_exchange(
                    seq,
                    seq.wrapping_add(1),
                    Ordering::Acquire,
                    Ordering::Relaxed,
                )
                .is_err()
        {
            return;
        }
        fence(Ordering::Release);
        let i = (seq / 2) as usize % WAYS;
        cache.generations[i].store(generation, Ordering::Relaxed);
        cache.entries[i].store(pack(kind, answer), Ordering::Relaxed);
        cache.seq.store(seq.wrapping_add(2), Ordering::Release);
    }
}

impl Clone for NqpIsTypeSite {
    /// A copied site starts cold.
    fn clone(&self) -> Self {
        Self::new(self.type_name)
    }
}
