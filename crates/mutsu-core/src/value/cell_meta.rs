//! A `ContainerCell`'s rarely used state in one word (ADR-19505 option C,
//! #21146).
//!
//! A cell used to carry its `of`-constraint, QuantHash weight, `is default`
//! value, snapshot counters, name, readonly code and three flags inline:
//! ~128 bytes, paid by every promoted element, `for` variable and rw
//! argument. Almost none of those cells ever has a constraint, a weight, a
//! default or a snapshot, but most have a name (every cell bench-array and
//! bench-hash make is named), so the state splits in two:
//!
//! - **Inline bits** — the name, the readonly code and the flags (the
//!   `Pair.freeze` mark among them) — live in
//!   [`CellMeta`]'s own word while the cell has no side box, so naming a cell
//!   never allocates.
//! - **The side box** ([`CellExtras`]) holds the rest. It is allocated the
//!   first time one of its fields is given a value, and the word then holds
//!   the box's address; the inline bits move into the box with it.
//!
//! # The word
//!
//! An inline word has bit 0 set ([`INLINE`]); a box address is 8-aligned, so
//! bit 0 tells the two apart. The word changes from inline bits to an address
//! exactly once, by a compare-exchange from the inline bits the new box was
//! filled from, and never changes again until the cell is dropped. So:
//!
//! - an updater of the inline bits compare-exchanges the word while it is
//!   inline; if the word turned into an address meanwhile, its exchange
//!   fails and it applies the update to the box's copy instead;
//! - the box's copy starts as the inline bits the winning exchange replaced,
//!   so no update is lost;
//! - a reader that loads an address (Acquire, pairing with the exchange's
//!   Release) sees the fully built box, and the box lives as long as the
//!   cell: only `Drop` (with `&mut`) frees it.

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};

use super::{CellConstraint, QuantHashWeightRef, Value, cell_snapshot};

/// Bit 0: the word holds inline bits, not a box address.
const INLINE: u64 = 1;
/// Bits 1-3: the readonly code (`encode_readonly_kind`, `DECIDED_WRITABLE`).
const READONLY_SHIFT: u32 = 1;
const READONLY_MASK: u64 = 0b111 << READONLY_SHIFT;
/// The cell's `of`-type is a native one (ADR-15309).
pub(super) const NATIVE_TYPED: u64 = 1 << 4;
/// The site that made the cell saw its variable declared untyped (#12007).
pub(super) const DECLARED_UNTYPED: u64 = 1 << 5;
/// Bits 32-63 hold a name.
const HAS_NAME: u64 = 1 << 6;
/// The QuantHash weight, the default or the `.VAR` mixin may hold a value
/// (#19323, #22983).
pub(super) const SIDE_EDGES: u64 = 1 << 7;
/// `Pair.freeze` made the cell read-only (`mark_container_frozen`).
pub(super) const FROZEN: u64 = 1 << 8;
/// The cell's address has been handed out as its identity
/// (`ContainerCell::identity_id`), so it can no longer adopt another
/// (#22042).
pub(super) const ID_TAKEN: u64 = 1 << 9;
const NAME_SHIFT: u32 = 32;

/// The fields a cell rarely gives a value, plus the inline bits once the box
/// exists.
#[derive(Debug)]
pub(super) struct CellExtras {
    /// The inline bits, moved here from the cell's word.
    inline: AtomicU64,
    /// When to publish a snapshot of the node this cell holds (ADR-18637 S3).
    pub(super) snapshot_counters: cell_snapshot::SnapshotCounters,
    pub(super) constraint: Mutex<Option<Arc<CellConstraint>>>,
    pub(super) quanthash_weight: Mutex<Option<QuantHashWeightRef>>,
    pub(super) default: Mutex<Option<Value>>,
    /// The `.VAR` descriptor a role was mixed into (`$x.VAR does R`), so
    /// every name bound to this container sees the mixin (#22983).
    pub(super) var_mixin: Mutex<Option<Value>>,
    /// An identity the cell adopted from the `.VAR` reflection its variable
    /// had before it was boxed at run time; 0 = none (#22042).
    pub(super) identity: AtomicU64,
    /// A computed operand name lives only as long as its private argument cell.
    pub(super) operand_name: std::sync::OnceLock<String>,
}

/// The word: inline bits or the address of the cell's [`CellExtras`].
#[derive(Debug)]
pub(super) struct CellMeta(AtomicU64);

/// The inline bits with `readonly` as the readonly code.
// Cost: O(1).
#[inline]
pub(super) fn with_readonly(bits: u64, readonly: u8) -> u64 {
    (bits & !READONLY_MASK) | (u64::from(readonly) << READONLY_SHIFT & READONLY_MASK)
}

/// The readonly code in `bits`.
// Cost: O(1).
#[inline]
pub(super) fn readonly_of(bits: u64) -> u8 {
    ((bits & READONLY_MASK) >> READONLY_SHIFT) as u8
}

/// The name in `bits`, if any.
// Cost: O(1).
#[inline]
pub(super) fn name_of(bits: u64) -> Option<crate::symbol::Symbol> {
    (bits & HAS_NAME != 0).then(|| crate::symbol::Symbol::from_raw((bits >> NAME_SHIFT) as u32))
}

impl CellMeta {
    /// A word with no name, no flags and no box.
    // Cost: O(1).
    pub(super) const fn new() -> Self {
        Self(AtomicU64::new(INLINE))
    }

    /// The box, if the cell has one.
    // Cost: O(1).
    #[inline]
    pub(super) fn extras(&self) -> Option<&CellExtras> {
        let word = self.0.load(Ordering::Acquire);
        if word & INLINE != 0 {
            return None;
        }
        // SAFETY: a word without `INLINE` is the address of a box this cell
        // owns (module docs): it was built before the Release exchange this
        // Acquire load synchronizes with, and only `Drop`, which needs
        // `&mut self`, frees it, so it outlives `&self`.
        Some(unsafe { &*(word as *const CellExtras) })
    }

    /// The box, allocated first if the cell has none.
    // Cost: O(1); one allocation the first time.
    pub(super) fn extras_or_init(&self) -> &CellExtras {
        loop {
            let word = self.0.load(Ordering::Acquire);
            if word & INLINE == 0 {
                // SAFETY: as in `extras`.
                return unsafe { &*(word as *const CellExtras) };
            }
            let boxed = Box::into_raw(Box::new(CellExtras {
                inline: AtomicU64::new(word),
                snapshot_counters: cell_snapshot::SnapshotCounters::default(),
                constraint: Mutex::new(None),
                quanthash_weight: Mutex::new(None),
                default: Mutex::new(None),
                var_mixin: Mutex::new(None),
                identity: AtomicU64::new(0),
                operand_name: std::sync::OnceLock::new(),
            }));
            let addr = boxed as u64;
            debug_assert_eq!(addr & INLINE, 0, "CellExtras is 8-aligned");
            match self
                .0
                .compare_exchange(word, addr, Ordering::AcqRel, Ordering::Acquire)
            {
                // SAFETY: `boxed` came from `Box::into_raw` above and is now
                // the cell's box, freed only by `Drop`.
                Ok(_) => return unsafe { &*boxed },
                // SAFETY: the exchange failed, so `boxed` was never
                // published; it is still uniquely owned here.
                Err(_) => drop(unsafe { Box::from_raw(boxed) }),
            }
        }
    }

    /// The box, through `&mut` (no other reference exists).
    // Cost: O(1).
    pub(super) fn extras_mut(&mut self) -> Option<&mut CellExtras> {
        let word = *self.0.get_mut();
        if word & INLINE != 0 {
            return None;
        }
        // SAFETY: the word is the address of the box this cell owns, and
        // `&mut self` excludes every other reference to it.
        Some(unsafe { &mut *(word as *mut CellExtras) })
    }

    /// The inline bits, wherever they live.
    // Cost: O(1): one load, two when the cell has a box.
    #[inline]
    pub(super) fn bits(&self) -> u64 {
        let word = self.0.load(Ordering::Acquire);
        if word & INLINE != 0 {
            return word;
        }
        // SAFETY: as in `extras`.
        unsafe { &*(word as *const CellExtras) }
            .inline
            .load(Ordering::Acquire)
    }

    /// Replace the inline bits with `f(bits)`, wherever they live; `f` may
    /// run more than once. Returns the bits it replaced.
    // Cost: O(1) expected (a compare-exchange loop).
    pub(super) fn update(&self, f: impl Fn(u64) -> u64) -> u64 {
        let mut word = self.0.load(Ordering::Acquire);
        while word & INLINE != 0 {
            let new = f(word) | INLINE;
            match self
                .0
                .compare_exchange_weak(word, new, Ordering::AcqRel, Ordering::Acquire)
            {
                Ok(old) => return old,
                Err(current) => word = current,
            }
        }
        // SAFETY: as in `extras`.
        let extras = unsafe { &*(word as *const CellExtras) };
        let mut bits = extras.inline.load(Ordering::Acquire);
        loop {
            match extras.inline.compare_exchange_weak(
                bits,
                f(bits) | INLINE,
                Ordering::AcqRel,
                Ordering::Acquire,
            ) {
                Ok(old) => return old,
                Err(current) => bits = current,
            }
        }
    }

    /// Record `name`, unless the cell already has one. Never allocates.
    // Cost: O(1) expected.
    pub(super) fn name_once(&self, name: crate::symbol::Symbol) {
        if self.bits() & HAS_NAME != 0 {
            return;
        }
        self.update(|bits| {
            if bits & HAS_NAME != 0 {
                bits
            } else {
                (bits & !(u64::from(u32::MAX) << NAME_SHIFT))
                    | HAS_NAME
                    | (u64::from(name.raw()) << NAME_SHIFT)
            }
        });
    }

    /// Set or clear `flag` (one of the flag constants).
    // Cost: O(1) expected.
    pub(super) fn set_flag(&self, flag: u64, on: bool) {
        if (self.bits() & flag != 0) == on {
            return;
        }
        self.update(|bits| if on { bits | flag } else { bits & !flag });
    }
}

impl Drop for CellMeta {
    fn drop(&mut self) {
        let word = *self.0.get_mut();
        if word & INLINE == 0 {
            // SAFETY: the word is the address of the box this cell owns, from
            // `Box::into_raw`; `&mut self` excludes every other reference, and
            // nothing else frees it.
            drop(unsafe { Box::from_raw(word as *mut CellExtras) });
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// #21146: `slot` (16 B), `published` (with `bound` folded in, the
    /// ADR-8069 amendment) and this word.
    #[test]
    fn container_cell_size() {
        assert_eq!(std::mem::size_of::<CellMeta>(), 8);
        assert!(
            std::mem::size_of::<super::super::ContainerCell>() <= 32,
            "ContainerCell is {} B",
            std::mem::size_of::<super::super::ContainerCell>()
        );
    }

    #[test]
    fn name_and_flags_stay_inline() {
        let meta = CellMeta::new();
        meta.name_once(crate::sym!("$a"));
        meta.name_once(crate::sym!("$b"));
        meta.set_flag(NATIVE_TYPED, true);
        meta.update(|b| with_readonly(b, 5));
        assert!(meta.extras().is_none());
        let bits = meta.bits();
        assert_eq!(
            name_of(bits).map(|s| s.as_str().to_owned()).as_deref(),
            Some("$a")
        );
        assert_eq!(readonly_of(bits), 5);
        assert!(bits & NATIVE_TYPED != 0);
    }

    #[test]
    fn inline_bits_move_into_the_box() {
        let meta = CellMeta::new();
        meta.name_once(crate::sym!("$x"));
        meta.set_flag(DECLARED_UNTYPED, true);
        let extras = meta.extras_or_init();
        *extras.default.lock().unwrap() = Some(Value::Int(3));
        assert!(meta.extras().is_some());
        meta.update(|b| with_readonly(b, 2));
        meta.set_flag(DECLARED_UNTYPED, false);
        let bits = meta.bits();
        assert_eq!(
            name_of(bits).map(|s| s.as_str().to_owned()).as_deref(),
            Some("$x")
        );
        assert_eq!(readonly_of(bits), 2);
        assert_eq!(bits & DECLARED_UNTYPED, 0);
    }

    #[test]
    fn racing_updates_survive_the_box_install() {
        let meta = std::sync::Arc::new(CellMeta::new());
        let handles: Vec<_> = (0..4)
            .map(|t| {
                let meta = meta.clone();
                std::thread::spawn(move || {
                    if t == 0 {
                        meta.extras_or_init();
                    } else {
                        meta.set_flag([NATIVE_TYPED, DECLARED_UNTYPED, SIDE_EDGES][t - 1], true);
                    }
                })
            })
            .collect();
        for h in handles {
            h.join().unwrap();
        }
        let bits = meta.bits();
        assert!(meta.extras().is_some());
        assert_eq!(
            bits & (NATIVE_TYPED | DECLARED_UNTYPED | SIDE_EDGES),
            NATIVE_TYPED | DECLARED_UNTYPED | SIDE_EDGES
        );
    }
}
