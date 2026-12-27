//! A stable per-container identity for `.WHICH`.
//!
//! `Array`/`Hash`/`Seq`/`Slip`/`Promise`/`Channel` `.WHICH` is reference-based,
//! exactly as raku's is — but it used the container's ADDRESS, and an address is
//! only unique among *live* objects. A `.WHICH` string always outlives its
//! object, so two temporaries could compare equal simply because the allocator
//! handed the second one the block the first had just freed:
//!
//! ```raku
//! say [1, 2].WHICH eq [3, 4, 5].WHICH;   # raku: False   mutsu was: True
//! ```
//!
//! [`WhichId`] replaces the address with a lazily minted, monotonically
//! increasing number that is never reused. It is deliberately *not* minted at
//! construction: a container that is never asked for its identity pays only the
//! eight bytes of the (untouched) counter.
//!
//! ## Why cloning resets it
//!
//! `Clone` yields a FRESH, unminted id rather than copying. The container types
//! embedding this are cloned in exactly two situations, and resetting is right
//! for both:
//!
//! - A genuinely new container (`my @b = @a`) must not share `@a`'s identity.
//! - A `Gc::make_mut` copy-on-write rebuild produces a new allocation, which is
//!   what the ADDRESS-derived identity already reported as a new object. So the
//!   id is never *less* stable than the pointer it replaces — it only stops two
//!   unrelated objects from colliding.
//!
//! In-place mutation of a live container (`@a.push(3)`) goes through the
//! aliased write path rather than `make_mut`, so it keeps both the allocation
//! and the id — `.WHICH` stays stable across a push, as in rakudo.

use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Mutex, OnceLock, Weak};

use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

impl crate::value::ContainerCell {
    /// The address identity shared by a scalar variable and its element aliases
    /// (ADR-0057). The GC never moves a live cell. A cell that adopted the
    /// identity of its variable's earlier `.VAR` reflection reports that one
    /// instead ([`Self::adopt_identity`], #22042).
    // Cost: O(1).
    pub fn identity_id(&self) -> u64 {
        let id = self.peek_identity_id();
        if id == self.address_id() {
            self.meta.set_flag(super::cell_meta::ID_TAKEN, true);
        }
        id
    }

    /// The identity [`Self::identity_id`] reports, without handing it out:
    /// the cell can still adopt another one afterwards. For a comparison
    /// whose result is not shown.
    // Cost: O(1).
    pub fn peek_identity_id(&self) -> u64 {
        if let Some(extras) = self.extras() {
            let adopted = extras.identity.load(Ordering::Acquire);
            if adopted != 0 {
                return adopted;
            }
        }
        self.address_id()
    }

    // Cost: O(1).
    fn address_id(&self) -> u64 {
        self as *const Self as usize as u64
    }

    /// Make `id` this cell's identity, unless the cell already handed out an
    /// identity. Returns whether the cell now reports `id`.
    ///
    /// For a variable boxed into a cell at run time (an `EVAL`'d closure or
    /// an escaping reflective capture over it), after a `.VAR` taken while
    /// the variable had no cell minted a counter id: the container is the
    /// same one, so its `.WHICH` must not change (#22042).
    // Cost: O(1); one allocation when the cell has no side box yet.
    pub fn adopt_identity(&self, id: u64) -> bool {
        if self.meta.bits() & super::cell_meta::ID_TAKEN != 0 {
            return false;
        }
        let extras = self.extras_or_init();
        if extras.identity.load(Ordering::Acquire) == id {
            return true;
        }
        // One cell per id: a stale reflection (one minted for an earlier
        // activation of the same name) must not give a second container the
        // identity another one already took.
        let mut adopted = ADOPTED_IDS
            .get_or_init(|| Mutex::new(std::collections::HashSet::new()))
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if adopted.contains(&id) {
            return false;
        }
        match extras
            .identity
            .compare_exchange(0, id, Ordering::AcqRel, Ordering::Acquire)
        {
            Ok(_) => {
                adopted.insert(id);
                true
            }
            Err(current) => current == id,
        }
    }
}

/// The reflection ids some cell adopted ([`crate::value::ContainerCell::adopt_identity`]).
/// Ids are never reused, so the set only grows, by one entry per run-time
/// boxing of a variable that was reflected first.
static ADOPTED_IDS: OnceLock<Mutex<std::collections::HashSet<u64>>> = OnceLock::new();

/// The cell described by a freshly built element `.VAR` Scalar. The
/// descriptor itself keeps its own Instance identity (`=:=` compares two
/// reads as different); only its `.WHICH` follows the shared cell.
// Cost: O(1) expected, one attribute lookup.
pub fn reflected_element_cell_id(value: &Value) -> Option<u64> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = value.view()
    else {
        return None;
    };
    if class_name.as_str() != "Scalar" {
        return None;
    }
    let map = attributes.as_map();
    let element = map.get("__mutsu_var_value")?;
    let ValueView::ContainerRef(cell) = element.view() else {
        return None;
    };
    Some(cell.identity_id())
}

/// Offset added to every id when it is SHOWN in a `.WHICH` string.
///
/// Rakudo's `.WHICH` of a reference object carries an address-sized number
/// (`Array|3168270547864`), and consumers tell a real object address from a
/// fallback by its digits (Data::Dump::Tree matches `\d ** 4`). The ids stay
/// small and never reused internally; the offset gives the displayed number the
/// same 13-digit magnitude without touching any id used as a table key.
pub const WHICH_SHOWN_BASE: u64 = 3_168_000_000_000;

/// The number a `.WHICH` string shows for the object identity `id`.
// Cost: O(1).
pub fn shown(id: u64) -> u64 {
    WHICH_SHOWN_BASE.wrapping_add(id)
}

/// Source of the ids. Starts at 1 so `0` can mean "not yet minted".
static NEXT_WHICH_ID: AtomicU64 = AtomicU64::new(1);

/// The id of the routine that a by-name handle (`&sin`, a grammar's rule)
/// stands for: one per declaration, however often the handle is made.
// Cost: O(1) (one lock and one table probe).
pub fn routine_id(package: Symbol, name: Symbol, is_regex: bool) -> u64 {
    type Ids = HashMap<(Symbol, Symbol, bool), u64>;
    static IDS: OnceLock<Mutex<Ids>> = OnceLock::new();
    let mut ids = IDS
        .get_or_init(Mutex::default)
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    *ids.entry((package, name, is_regex))
        .or_insert_with(|| NEXT_WHICH_ID.fetch_add(1, Ordering::Relaxed))
}

/// An id not minted yet, of a container a program made exist
/// ([`WhichId::note_vivified`]).
const VIVIFIED: u64 = u64::MAX;

/// A lazily assigned, never-reused object id, embedded in a container's data.
#[derive(Debug, Default)]
pub struct WhichId(AtomicU64);

impl WhichId {
    /// This container's id, minting one on first use.
    ///
    /// Racing threads may both mint; the loser's number is simply discarded and
    /// both observe the winner's, so the id a container reports is stable from
    /// the first read onward.
    pub fn get(&self) -> u64 {
        match self.0.load(Ordering::Relaxed) {
            unminted @ (0 | VIVIFIED) => {
                let minted = NEXT_WHICH_ID.fetch_add(1, Ordering::Relaxed);
                match self.0.compare_exchange(
                    unminted,
                    minted,
                    Ordering::Relaxed,
                    Ordering::Relaxed,
                ) {
                    Ok(_) => minted,
                    Err(won) => won,
                }
            }
            id => id,
        }
    }
}

impl WhichId {
    /// Make this (still unminted) id the same object identity as `source`: a
    /// read-only snapshot of a shared container is that container, not a new
    /// object.
    // Cost: O(1).
    pub fn adopt(&self, source: &WhichId) {
        let id = source.get();
        let held = self.0.load(Ordering::Relaxed);
        if matches!(held, 0 | VIVIFIED) {
            let _ = self
                .0
                .compare_exchange(held, id, Ordering::Relaxed, Ordering::Relaxed);
        }
    }
}

impl WhichId {
    /// Note that a program made this container exist: it was given to a
    /// constructor, assigned to, read by an accessor or emptied. Rakudo makes the container of an `@` or `%`
    /// attribute on its first use, and a `clone` shares one that exists
    /// (`InstanceAttrs::to_clone_map`, #24045).
    // Cost: O(1).
    pub fn note_vivified(&self) {
        if self.is_vivified() {
            return;
        }
        let _ = self
            .0
            .compare_exchange(0, VIVIFIED, Ordering::Relaxed, Ordering::Relaxed);
    }

    /// Whether [`Self::note_vivified`] was called, or the container's identity
    /// was asked for.
    // Cost: O(1).
    pub fn is_vivified(&self) -> bool {
        self.0.load(Ordering::Relaxed) != 0
    }
}

impl WhichId {
    /// Give this (fresh) id the identity `source` holds, minted or not, without
    /// minting one: an in-place refill of a live container (`@a = ...` storing
    /// into `@a`'s Array, #19758) writes new contents into the SAME object, so
    /// the data it writes must keep that object's identity. The refill makes
    /// the container exist ([`Self::note_vivified`]).
    // Cost: O(1).
    pub fn inherit(&mut self, source: &WhichId) {
        *self.0.get_mut() = source.0.load(Ordering::Relaxed);
        self.note_vivified();
    }
}

impl Clone for WhichId {
    fn clone(&self) -> Self {
        Self::default()
    }
}

/// `WhichId` is identity, not content: it must never make two structurally
/// equal containers compare unequal (`[1,2] eqv [1,2]` is `True`), so every
/// `WhichId` is equal to every other.
impl PartialEq for WhichId {
    fn eq(&self, _other: &Self) -> bool {
        true
    }
}

impl Eq for WhichId {}

/// The same never-reused identity for a container whose payload is a bare
/// `Arc<Vec<Value>>` and so has nowhere to embed a [`WhichId`] — `Slip`.
///
/// Keyed by address like the buggy scheme it replaces, but each entry keeps a
/// `Weak` to the object the id was minted for. When the allocator hands a new
/// object the address of a dead one, that `Weak` no longer upgrades and a fresh
/// id is minted — which is exactly the collision the embedded `WhichId` avoids
/// by construction. Entries are only created for slips whose identity is
/// actually asked for, and dead ones are swept whenever the table doubles.
pub fn slip_which_id(items: &std::sync::Arc<Vec<Value>>) -> u64 {
    static TABLE: OnceLock<Mutex<SlipIds>> = OnceLock::new();
    let mut table = TABLE
        .get_or_init(|| {
            Mutex::new(SlipIds {
                ids: HashMap::new(),
                sweep_at: 64,
            })
        })
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    let key = std::sync::Arc::as_ptr(items) as usize;
    if let Some((weak, id)) = table.ids.get(&key)
        && weak.upgrade().is_some()
    {
        return *id;
    }
    let id = NEXT_WHICH_ID.fetch_add(1, Ordering::Relaxed);
    table
        .ids
        .insert(key, (std::sync::Arc::downgrade(items), id));
    if table.ids.len() >= table.sweep_at {
        table.ids.retain(|_, (weak, _)| weak.upgrade().is_some());
        table.sweep_at = (table.ids.len() * 2).max(64);
    }
    id
}

struct SlipIds {
    ids: HashMap<usize, (Weak<Vec<Value>>, u64)>,
    /// Table size at which dead entries are swept, doubled after each sweep so
    /// the amortized cost per mint stays constant.
    sweep_at: usize,
}

#[cfg(test)]
mod tests {
    use super::WhichId;

    /// The container types this is embedded in are the two hottest in the
    /// interpreter, so the cost of the change is pinned here: one `AtomicU64`,
    /// no padding growth beyond it.
    #[test]
    fn embedding_costs_one_word() {
        use std::mem::size_of;
        assert_eq!(size_of::<WhichId>(), 8, "the id is a single AtomicU64");
        // ArrayData/HashData are `Vec`/`HashMap` plus a handful of `Option`s,
        // all 8-aligned, so the field adds exactly its own size.
        assert_eq!(size_of::<crate::value::ArrayData>() % 8, 0);
        assert_eq!(size_of::<crate::value::HashData>() % 8, 0);
        // Measured 2026-09-07: 200 -> 208 bytes for both, i.e. exactly the
        // field, with no padding growth. Pinned so a later field cannot slip in
        // unmeasured on the two hottest container types.
        // `ArrayData` then went 208 -> 216 on 2026-09-23 (#9121): the `head`
        // offset that makes a front shift amortized O(1) instead of a memmove
        // of the whole array. It stayed at 216 on 2026-09-24 (#9235): the
        // `nqp_elem` kind of an `nqp::list_i`/`_n`/`_s` took the 8 bytes that
        // `shape` gave back by becoming a boxed slice instead of a `Vec`.
        // It went 216 -> 200 on 2026-11-11 (#17429): the `initialized` hole
        // set hashes with `FxBuildHasher`, which is zero-sized, where std's
        // `RandomState` is two words.
        // It went 200 -> 216 on 2026-11-22 (ADR-18637): `snapshot_version`, the
        // set-once mutation counter a published lock-free snapshot of the node
        // validates against (a `OnceLock<Arc<_>>`: 16 bytes, race-free to set
        // from `&self` without `unsafe`).
        // It went 216 -> 224 on 2026-12-03 (ADR-19760): `lazy_tail`, the
        // boxed unreified source of an `@` array assigned a lazy list.
        // It went 224 -> 232 on 2026-12-12 (ADR-20967): `composition`, the
        // role a `does` put on the node, one `Option<Gc<_>>` word.
        assert_eq!(size_of::<crate::value::ArrayData>(), 232);
        // `HashData` then went 208 -> 192 on 2026-09-13 (ADR-0103): its two maps
        // (`map` and `original_keys`) carry their `BuildHasher` inline, and
        // `foldhash::fast::RandomState` is one `u64` where std's `RandomState`
        // is two — 8 bytes back per map. A free shrink of the hottest container
        // type, pinned here so it cannot silently regress.
        // It went 192 -> 208 on 2026-12-03 (#19975): `snapshot_version`, the
        // `ArrayData` twin above (a `OnceLock<Arc<_>>`, set race-free from
        // `&self` without `unsafe`), so a shared hash's key read can be served
        // from a lock-free snapshot (ADR-18637 for hashes).
        // It went 208 -> 216 on 2026-12-12 (ADR-20967): `composition`, the
        // `ArrayData` twin above.
        assert_eq!(size_of::<crate::value::HashData>(), 216);
    }

    #[test]
    fn ids_are_stable_and_distinct() {
        let a = WhichId::default();
        let b = WhichId::default();
        assert_eq!(a.get(), a.get(), "an id is stable once minted");
        assert_ne!(a.get(), b.get(), "two containers get different ids");
    }

    #[test]
    fn cloning_mints_a_fresh_id() {
        let a = WhichId::default();
        let first = a.get();
        let copy = a.clone();
        assert_ne!(first, copy.get(), "a clone is a different object");
    }

    #[test]
    fn all_ids_compare_equal() {
        // Structural equality must ignore identity (`[1,2] eqv [1,2]`).
        let a = WhichId::default();
        let b = WhichId::default();
        let _ = a.get();
        assert_eq!(a, b);
    }
}
