//! The lookup structure behind the built-in method table (ADR-11276 §2.6):
//! every group's rows, resolved once per process along each shape's MRO.

use super::table_const::{
    ALL, ARITIES, ENTRY_IDS, ENTRY_KEYS, ENTRY_START, FRAME_NAMES, MRO_EARLY_NAMES, MUT_ARITIES,
    NAME_ROWS, NAME_START, NAMES, SHAPES, TYPE_SHAPES,
};
use super::{MethodRow, PackedRow, RowFlags};
use crate::symbol::Symbol;
use crate::value::{DispatchShape, Value, ValueView};
use std::cell::RefCell;

use super::{collections, ctors_mop, instances, io_concurrency, mutating, scalars};

mod preemptive;
mod seq_consumes;
pub(crate) use preemptive::{invoke_preemptive_any_row, preemptive_any_row, preemptive_mu_row};
pub(crate) use seq_consumes::{
    seq_consumes, seq_lazy_ok, seq_pulls_one, seq_refuses_arity, seq_resolved_owner,
};

/// Every group's families. A group is one slice of ADR-11276 §10 and owns a
/// directory of its own, so a slice adds its rows to its group's
/// `FAMILIES` and never edits this list: the groups are listed here once, in
/// slice 3A.
pub(super) static GROUPS: &[&[&[MethodRow]]] = &[
    scalars::FAMILIES,
    collections::FAMILIES,
    instances::FAMILIES,
    io_concurrency::FAMILIES,
    mutating::FAMILIES,
    ctors_mop::FAMILIES,
    // Last, so a twin or late row stands behind every pure row it shares an
    // owner, name and arity with (ADR-11276 §9.136).
    collections::LATE_FAMILIES,
];

/// Every row of every group, in registration order.
#[cfg(test)]
pub(super) fn all_rows() -> impl Iterator<Item = &'static MethodRow> {
    GROUPS
        .iter()
        .flat_map(|families| families.iter().flat_map(|rows| rows.iter()))
}

/// What a call's receiver is to the table: an instance of a shape, or the type
/// object of a built-in type (`Int` in `Int.Bool`). A type object answers only
/// the rows flagged [`RowFlags::TYPE_OBJECT_OK`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) struct Receiver {
    pub(crate) shape: DispatchShape,
    pub(crate) type_object: bool,
}

impl Receiver {
    /// The receiver of an instance of `shape`.
    // Cost: O(1).
    pub(crate) const fn instance(shape: DispatchShape) -> Receiver {
        Receiver {
            shape,
            type_object: false,
        }
    }

    /// The receiver of the type object of `shape`'s type.
    // Cost: O(1).
    pub(crate) const fn type_object(shape: DispatchShape) -> Receiver {
        Receiver {
            shape,
            type_object: true,
        }
    }

    /// What `target` is to the table, or `None` when the table does not
    /// answer calls on it: it is neither a plain instance of a shape nor the
    /// type object of one.
    // Cost: O(1), a tag probe; a `Package` also looks its name up.
    #[inline]
    pub(crate) fn of(target: &Value) -> Option<Receiver> {
        match target.receiver_shape() {
            Some(shape) => Some(Receiver::instance(shape)),
            None => target.type_object_shape().map(Receiver::type_object),
        }
    }

    /// [`Self::of`], and also a settled `Seq` (`DispatchShape::Seq`) and an
    /// instance of a user class over a buffer (`class B does Blob[uint8] is
    /// repr('VMArray')`, [`super::blob::user_buffer_receiver`], §9.107). For the
    /// entries that run after the Seq consumption step
    /// (`reify_or_consume_seq_target`), which has already decided what the call
    /// does to the body, and after the user's own methods were looked up; the
    /// call-site lane and the by-name mutating entry run before them and use
    /// [`Self::of`].
    // Cost: O(1), a tag probe; a `Seq` also reads its state, a `Package` looks its
    // name up, an instance of a user class asks the buffer-class registry.
    #[inline]
    pub(crate) fn of_settled(target: &Value) -> Option<Receiver> {
        match target.receiver_shape() {
            Some(shape) => Some(Receiver::instance(shape)),
            None => match target.settled_seq_shape() {
                Some(shape) => Some(Receiver::instance(shape)),
                None => target
                    .type_object_shape()
                    .map(Receiver::type_object)
                    .or_else(|| super::blob::user_buffer_receiver(target)),
            },
        }
    }

    /// The receiver packed into a byte: the shape and a type-object bit.
    // Cost: O(1).
    pub(crate) const fn to_bits(self) -> u8 {
        self.shape as u8 | ((self.type_object as u8) << 7)
    }
}

/// A row's index in the table: what a call site's inline cache remembers
/// (`vm_method_site_lane`). Stable for the life of the process.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct RowId(u16);

impl RowId {
    /// The id as the `u16` a site cache word packs.
    pub(crate) fn to_bits(self) -> u16 {
        self.0
    }

    /// The id a site cache word packed with [`Self::to_bits`]. Only ever
    /// given bits that came from `to_bits` in this process.
    pub(crate) fn from_bits(bits: u16) -> Self {
        Self(bits)
    }
}

/// The memo's marker for a symbol not yet looked up.
const UNKNOWN: u16 = u16::MAX;
/// The memo's marker for a symbol that names no row.
const NO_NAME: u16 = u16::MAX - 1;

thread_local! {
    /// Per symbol id, its index in [`NAMES`] (or a marker). A symbol is
    /// interned at run time, so the compile-time index cannot be keyed by it;
    /// each distinct name pays one binary search per thread, the first time it
    /// is asked about.
    static NAME_MEMO: RefCell<Vec<u16>> = const { RefCell::new(Vec::new()) };
}

/// `method`'s index in [`NAMES`], if some row is named so.
// Cost: O(1) after the first ask per thread; O(log u * len), u = distinct row
// names, len = name length, on the first.
#[inline]
pub(super) fn name_index(method: Symbol) -> Option<usize> {
    let id = method.id() as usize;
    let cached = NAME_MEMO.try_with(|memo| memo.borrow().get(id).copied());
    match cached {
        Ok(Some(idx)) if idx != UNKNOWN => return (idx != NO_NAME).then_some(usize::from(idx)),
        _ => {}
    }
    let found = NAMES.binary_search(method.as_str()).ok();
    let marker = found.map_or(NO_NAME, |idx| idx as u16);
    // A thread that is being torn down has no memo; the answer stands without it.
    let _ = NAME_MEMO.try_with(|memo| {
        let mut memo = memo.borrow_mut();
        if memo.len() <= id {
            memo.resize(id + 1, UNKNOWN);
        }
        memo[id] = marker;
    });
    found
}

/// Whether some row is named `method` and takes `arity` arguments: the test
/// every lookup makes first.
// Cost: O(1), a memo read and a bit test.
#[inline]
pub(crate) fn names_a_row(method: Symbol, arity: usize) -> bool {
    arity < 8 && name_index(method).is_some_and(|name| ARITIES[name] & (1 << arity) != 0)
}

/// Whether a call of `method` takes the by-name cascade's early walk of the
/// receiver's late rows: some row of the name is [`RowFlags::MRO_EARLY`].
// Cost: O(1), a memo read and a table read.
#[inline]
pub(crate) fn walks_mro_early(method: Symbol) -> bool {
    name_index(method).is_some_and(|name| MRO_EARLY_NAMES[name])
}

/// Whether any mutating row is named `method` and takes `arity` arguments:
/// the test every [`invoke_mut`](super::invoke_mut) call makes first. A call
/// longer than the masks go answers by bit 7, which only a slurpy row sets.
// Cost: O(1), a memo read and a bit test.
#[inline]
pub(crate) fn names_a_mut_row(method: Symbol, arity: usize) -> bool {
    name_index(method).is_some_and(|name| MUT_ARITIES[name] & (1 << arity.min(7)) != 0)
}

/// Whether some [`Handler::Frame`](super::Handler::Frame) row is named
/// `method`: the test every [`invoke_frame`](super::invoke_frame) call makes
/// first.
// Cost: O(1), a memo read.
#[inline]
pub(crate) fn names_a_frame_row(method: Symbol) -> bool {
    name_index(method).is_some_and(|name| FRAME_NAMES[name])
}

/// Whether a receiver of `receiver` may have a row for `method`: the second
/// bit test, once the receiver is known. `false` is definite.
// Cost: O(1), a memo read and a bit test.
#[inline]
pub(crate) fn shape_has_row(receiver: Receiver, method: Symbol) -> bool {
    let Some(name) = name_index(method) else {
        return false;
    };
    let bits = if receiver.type_object {
        TYPE_SHAPES[name]
    } else {
        SHAPES[name]
    };
    bits & (1 << (receiver.shape as u128)) != 0
}

/// The most positional arguments any row `receiver` reaches for `method`
/// takes, when the name has rows for it and none is slurpy (a call with more
/// positionals than that cannot bind: Rakudo's "Too many positionals passed").
// Cost: O(a * log e), a = 8 arities, e = entries of the method's name.
pub(crate) fn max_row_arity(receiver: Receiver, method: Symbol) -> Option<usize> {
    if resolve(receiver, method, 7).is_some() {
        return None;
    }
    (0..7)
        .rev()
        .find(|&arity| resolve(receiver, method, arity).is_some())
}

/// The fewest and the most positional arguments the rows `receiver` reaches
/// for `method` take (7 for a slurpy row), when it reaches any.
// Cost: O(a * log e), a = 8 arities, e = entries of the method's name.
pub(crate) fn row_arity_range(receiver: Receiver, method: Symbol) -> Option<(usize, usize)> {
    let min = (0..8).find(|&arity| resolve(receiver, method, arity).is_some())?;
    let max = (min..8)
        .rev()
        .find(|&arity| resolve(receiver, method, arity).is_some())
        .unwrap_or(min);
    Some((min, max))
}

/// The row a receiver dispatches `method` to when called with `arity`
/// positional arguments, if the table has one.
// Cost: O(log e), e = entries of the method's name (a memo read, two bit
// tests and a binary search).
#[inline]
pub(crate) fn resolve(receiver: Receiver, method: Symbol, arity: usize) -> Option<RowId> {
    let name = name_index(method)?;
    if arity >= 8 || ARITIES[name] & (1 << arity) == 0 || !shape_has_row(receiver, method) {
        return None;
    }
    if let Some(id) = revision_row(receiver, name, method, arity) {
        return Some(id);
    }
    let key = u16::from(receiver.to_bits()) << 8 | arity as u16;
    let (lo, hi) = (
        usize::from(ENTRY_START[name]),
        usize::from(ENTRY_START[name + 1]),
    );
    let at = ENTRY_KEYS[lo..hi].binary_search(&key).ok()?;
    Some(RowId(ENTRY_IDS[lo + at]))
}

/// The [`RowFlags::REVISION_E`] row the receiver's own type declares for
/// `method` at `arity`, when the program's revision is 6.e: language revision
/// 6.e adds a method over one a shaped type answers from an ancestor under
/// 6.d (`Complex.sign`, `Int.pick`; ADR-11276 §9.149). The shape tables are
/// static, so it is looked up here, ahead of the shape's entry.
// Cost: O(1) for a name with no such row (one memoized bit); otherwise a
// thread-local read and O(k) to find the row, k = rows named `method`.
#[inline]
fn revision_row(receiver: Receiver, name: usize, method: Symbol, arity: usize) -> Option<RowId> {
    if receiver.type_object || !revision_names()[name] {
        return None;
    }
    let owner = Symbol::intern(receiver.shape.type_name());
    owner_row(owner, method, arity).filter(|&id| row(id).flags.contains(RowFlags::REVISION_E))
}

/// Per entry of [`NAMES`], whether some [`RowFlags::REVISION_E`] row has the
/// name. Built on the first lookup, not on the startup path.
// Cost: O(1) after the first call; that call is O(r), r = rows.
fn revision_names() -> &'static [bool] {
    static NAMES_WITH_REVISION: std::sync::OnceLock<Vec<bool>> = std::sync::OnceLock::new();
    NAMES_WITH_REVISION.get_or_init(|| {
        let mut with = vec![false; NAMES.len()];
        for row in ALL
            .iter()
            .filter(|row| row.flags.contains(RowFlags::REVISION_E))
        {
            if let Ok(idx) = NAMES.binary_search(row.name()) {
                with[idx] = true;
            }
        }
        with
    })
}

/// The ids of the rows named `NAMES[name]`, in registration order.
// Cost: O(1).
fn rows_named(name: usize) -> &'static [u16] {
    &NAME_ROWS[usize::from(NAME_START[name])..usize::from(NAME_START[name + 1])]
}

/// The rows each owner declares under one name, grouped by owner and sorted
/// by the owner's symbol id, each group in registration order, leaving out
/// [`RowFlags::DEFERRAL_BASE`] rows: what [`owner_row`], [`owner_rows_at`]
/// and [`owner_declares`] read, so a lookup visits only the owner's own rows
/// rather than every owner's rows of a busy name (`new`, `Str`). Built per
/// name on its first lookup (the table is static); [`RowFlags::in_force`]
/// (the revision gate) is applied per lookup.
struct OwnerGroups {
    /// An owner's symbol id and the end of its rows in `ids`; they start where
    /// the previous owner's end.
    owners: Box<[(u32, usize)]>,
    ids: Box<[u16]>,
}

impl OwnerGroups {
    /// The ids of the rows of the owner with symbol id `owner`.
    // Cost: O(log o), o = owners.
    fn rows_of(&self, owner: u32) -> &[u16] {
        let Ok(at) = self.owners.binary_search_by_key(&owner, |(o, _)| *o) else {
            return &[];
        };
        let start = at.checked_sub(1).map_or(0, |prev| self.owners[prev].1);
        &self.ids[start..self.owners[at].1]
    }
}

// Cost: O(1) after a name's first lookup; that lookup is O(k log k), k = rows
// named `NAMES[name]` (one owner intern each).
fn owner_groups(name: usize) -> &'static OwnerGroups {
    static GROUPS_BY_NAME: std::sync::OnceLock<Box<[std::sync::OnceLock<OwnerGroups>]>> =
        std::sync::OnceLock::new();
    let by_name = GROUPS_BY_NAME.get_or_init(|| {
        (0..NAMES.len())
            .map(|_| std::sync::OnceLock::new())
            .collect()
    });
    by_name[name].get_or_init(|| {
        let mut rows: Vec<(u32, u16)> = rows_named(name)
            .iter()
            .map(|&id| (ALL[usize::from(id)], id))
            .filter(|(row, _)| !row.flags.contains(RowFlags::DEFERRAL_BASE))
            .map(|(row, id)| (Symbol::intern(row.owner()).id(), id))
            .collect();
        // Stable: an owner's rows stay in registration order.
        rows.sort_by_key(|(owner, _)| *owner);
        let mut owners: Vec<(u32, usize)> = Vec::with_capacity(rows.len());
        for (at, (owner, _)) in rows.iter().enumerate() {
            match owners.last_mut() {
                Some((last, end)) if last == owner => *end = at + 1,
                _ => owners.push((*owner, at + 1)),
            }
        }
        OwnerGroups {
            owners: owners.into(),
            ids: rows.into_iter().map(|(_, id)| id).collect(),
        }
    })
}

/// The ids of the rows `owner` declares under `NAMES[name]` (see
/// [`owner_groups`]), the revision gate applied.
// Cost: O(log o) to find the owner, o = owners with rows of the name, plus
// O(m) to iterate, m = the owner's rows of the name.
fn owner_rows_named(owner: Symbol, name: usize) -> impl Iterator<Item = u16> + Clone {
    owner_groups(name)
        .rows_of(owner.id())
        .iter()
        .copied()
        .filter(|&id| ALL[usize::from(id)].flags.in_force())
}

/// The row `owner` declares for `method` taking `arity` positional arguments,
/// whatever the receiver is: the lookup of a receiver that has no shape. A
/// slurpy row answers every arity from its own up, however long.
// Cost: O(1) to find the owner's rows of `method`, plus O(m) over them,
// m = that owner's rows of the name.
pub(crate) fn owner_row(owner: Symbol, method: Symbol, arity: usize) -> Option<RowId> {
    let declared = owner_rows_named(owner, name_index(method)?);
    if let Some(arity) = u8::try_from(arity).ok()
        && let Some(id) = declared
            .clone()
            .find(|&id| ALL[usize::from(id)].arities().contains(&arity))
    {
        return Some(RowId(id));
    }
    let id = declared
        .clone()
        .find(|&id| ALL[usize::from(id)].flags.contains(RowFlags::SLURPY))?;
    (arity >= usize::from(ALL[usize::from(id)].arity)).then_some(RowId(id))
}

/// Every row `owner` declares for `method` that takes `arity` positional
/// arguments, in registration order: a fixed-arity row, then a slurpy one
/// whose arity it reaches. [`owner_row`] is the first of them; the MRO walk
/// (`invoke_mro`) tries each in turn, as a pure row's interpreter twin
/// (ADR-11276 §9.135) answers the receivers the pure one declines.
// Cost: O(1) to find the owner's rows of `method`, plus O(m) over them,
// m = that owner's rows of the name.
pub(crate) fn owner_rows_at(
    owner: Symbol,
    method: Symbol,
    arity: usize,
) -> impl Iterator<Item = RowId> {
    let rows = name_index(method).map(|name| owner_rows_named(owner, name));
    let fixed = rows.clone().into_iter().flatten().filter(move |&id| {
        u8::try_from(arity).is_ok_and(|a| ALL[usize::from(id)].arities().contains(&a))
    });
    let slurpy = rows.into_iter().flatten().filter(move |&id| {
        let row = ALL[usize::from(id)];
        row.flags.contains(RowFlags::SLURPY)
            && !u8::try_from(arity).is_ok_and(|a| row.arities().contains(&a))
            && arity >= usize::from(row.arity)
    });
    fixed.chain(slurpy).map(RowId)
}

/// Whether `owner` declares a late row for `method` at any arity: an
/// [`RowFlags::OWNER_ONLY`] row whose handler needs the interpreter, the kind
/// [`invoke_mro_late`](super::invoke_mro_late) answers. A receiver family whose
/// late rows are reached by their own entry (`Match`'s, ADR-11276 §9.227)
/// asks this before the receiver's MRO.
// Cost: O(1) to find the owner's rows of `method`, plus O(m) over them,
// m = that owner's rows of the name.
pub(crate) fn owner_declares_late(owner: Symbol, method: Symbol) -> bool {
    name_index(method).is_some_and(|name| {
        owner_rows_named(owner, name).any(|id| {
            let row = ALL[usize::from(id)];
            row.flags.contains(RowFlags::OWNER_ONLY) && row.needs_interp()
        })
    })
}

/// Whether `owner` declares a row for `method` at any arity: what `.can` asks
/// of an owner a shapeless receiver's rows are found under.
// Cost: O(|owner|) to find its symbol, plus O(m), m = the owner's rows of the name.
pub(crate) fn owner_declares(owner: &str, method: Symbol) -> bool {
    // Building the name's groups interns every owner a row of it names, so
    // an owner the symbol table does not know has none of them.
    name_index(method).is_some_and(|name| {
        owner_groups(name);
        Symbol::lookup(owner).is_some_and(|owner| owner_rows_named(owner, name).next().is_some())
    })
}

/// [`owner_declares`] for an owner already interned.
// Cost: as [`owner_declares`], less the symbol lookup.
pub(crate) fn owner_declares_sym(owner: Symbol, method: Symbol) -> bool {
    name_index(method).is_some_and(|name| {
        owner_groups(name);
        owner_rows_named(owner, name).next().is_some()
    })
}

/// The roles mixed into `target` (a `Mixin`) that are catalog owners with a
/// row for `method`, the most recently applied first: a mixin reaches the rows
/// of its roles ahead of its inner value's (`X::Promise::Broken.gist`, the
/// wrapper role of a broken promise's exception). `None` when there are none.
// Cost: O(1) for a non-`Mixin`, a name no row has, or a composition seen
// before (thread-local memo); otherwise O(k log k), k = roles mixed into the value.
pub(crate) fn mixin_role_owners_of(target: &Value, method: &str) -> Option<Vec<String>> {
    let ValueView::Mixin(_, mixins) = target.view() else {
        return None;
    };
    let method = Symbol::intern(method);
    name_index(method)?;
    // The answer is a function of the shared, never-mutated-in-place override
    // node and the method name, so a CArray element store asked it once per
    // composition instead of rendering every role name per call (15k Ir,
    // #16215). The entry owns a clone of the node: its address stays valid.
    type Memo = rustc_hash::FxHashMap<
        (usize, Symbol, bool),
        (
            crate::gc::Gc<crate::value::MixinOverrides>,
            Option<Vec<String>>,
        ),
    >;
    thread_local! {
        static OWNERS_MEMO: std::cell::RefCell<Memo> = std::cell::RefCell::default();
    }
    // Rows of revision 6.e are in force or not (`RowFlags::in_force`).
    let key = (
        &**mixins as *const crate::value::MixinOverrides as usize,
        method,
        crate::parser::unit_revisions::revision_e_methods_visible(),
    );
    if let Some(hit) = OWNERS_MEMO.with(|memo| memo.borrow().get(&key).map(|(_, v)| v.clone())) {
        return hit;
    }
    let owners: Vec<String> = crate::value::types::mixin_roles_applied_last_first(mixins, "")
        .into_iter()
        .filter(|role| owner_declares(role, method))
        .collect();
    let owners = (!owners.is_empty()).then_some(owners);
    OWNERS_MEMO.with(|memo| {
        let mut memo = memo.borrow_mut();
        if memo.len() >= 4096 {
            memo.clear();
        }
        memo.insert(key, (mixins.clone(), owners.clone()));
    });
    owners
}

/// Whether some class-method row ([`RowFlags::CLASS_METHOD`]) is named
/// `method`: the cheap test ahead of a type object's MRO walk, so `Foo.new`
/// and the like pay one hash probe.
// Cost: O(1) after the first call; that call is O(r), r = rows.
pub(crate) fn class_method_named(method: &str) -> bool {
    static NAMES_OF: std::sync::OnceLock<rustc_hash::FxHashSet<&'static str>> =
        std::sync::OnceLock::new();
    NAMES_OF
        .get_or_init(|| {
            ALL.iter()
                .filter(|row| row.flags.contains(RowFlags::CLASS_METHOD))
                .map(|row| row.name())
                .collect()
        })
        .contains(method)
}

/// Whether `owner` declares a class method of a built-in type
/// ([`RowFlags::CLASS_METHOD`]): `Promise`, `Supply`, `Seq`, `Thread`, `List`,
/// ... The type object of such an owner, or of a user subclass of it, reaches
/// its class-method rows.
// Cost: O(1) after the first call; that call is O(r), r = rows.
pub(crate) fn class_method_owner(owner: &str) -> bool {
    static OWNERS: std::sync::OnceLock<rustc_hash::FxHashSet<&'static str>> =
        std::sync::OnceLock::new();
    OWNERS
        .get_or_init(|| {
            ALL.iter()
                .filter(|row| row.flags.contains(RowFlags::CLASS_METHOD))
                .map(|row| row.owner())
                .collect()
        })
        .contains(owner)
}

/// Whether `owner` has a row for `method` that exists in the program's language
/// revision, at any arity and of any kind (a deferral base included): what
/// introspection asks of an owner (ADR-14032).
// Cost: O(k), k = rows named `method`.
pub(crate) fn owner_has_row(owner: &str, method: &str) -> bool {
    NAMES.binary_search(method).is_ok_and(|name| {
        rows_named(name).iter().any(|&id| {
            ALL[usize::from(id)].owner() == owner && ALL[usize::from(id)].flags.in_force()
        })
    })
}

/// The names of the rows `owner` declares, in registration order, each once:
/// the method table of an owner Rakudo's snapshot does not list (ADR-14032).
// Cost: O(log p + r) expected, p = builtin owners, r = this owner's rows.
pub(crate) fn owner_row_names(owner: &str) -> Vec<&'static str> {
    let mut names: Vec<&'static str> = Vec::new();
    let mut seen = rustc_hash::FxHashSet::default();
    for &id in super::table_const::rows_of_owner(owner) {
        let row = ALL[usize::from(id)];
        if row.flags.in_force() && seen.insert(row.name()) {
            names.push(row.name());
        }
    }
    names
}

/// Whether some row named `method`, of any owner, binds the named argument
/// `key`: one that lists it, or one that binds every named argument
/// ([`RowFlags::ANY_NAMED`]). A name no row binds is one the method swallows
/// through the implicit `*%_` of a Raku method; one some row binds is that
/// row's (an interpreter twin reading `:as` of `unique`).
// Cost: O(k * n), k = rows named `method`, n = names each declares.
pub(crate) fn some_row_binds_named(method: Symbol, key: &str) -> bool {
    name_index(method).is_some_and(|name| {
        rows_named(name).iter().any(|&id| {
            let row = ALL[usize::from(id)];
            row.flags.contains(RowFlags::ANY_NAMED) || row.named().any(|name| name == key)
        })
    })
}

/// Whether a row `owner` declares for `method` binds the named argument `key`;
/// with no `key`, whether there is such a row.
// Cost: O(log p + r * n), p = builtin owners, r = this owner's rows, n = names
// a row declares.
pub(crate) fn owner_binds_named(owner: &str, method: &str, key: Option<&str>) -> bool {
    super::table_const::rows_of_owner(owner).iter().any(|&id| {
        let row = ALL[usize::from(id)];
        row.name() == method
            && key.is_none_or(|key| {
                row.flags.contains(RowFlags::ANY_NAMED) || row.named().any(|name| name == key)
            })
    })
}

/// Whether some row is named `method`, at any arity and of any owner.
// Cost: O(1), a memo read.
pub(crate) fn names_any_row(method: Symbol) -> bool {
    name_index(method).is_some()
}

/// The [`RowFlags::DEFERRAL_BASE`] row `owner` declares for `method`: the base
/// candidate of a user override's deferral chain. No arity: the receiver comes
/// first and the rest is the override's own argument list.
// Cost: O(k), k = rows named `method`.
pub(crate) fn base_row(owner: Symbol, method: Symbol) -> Option<RowId> {
    let owner = owner.as_str();
    rows_named(name_index(method)?)
        .iter()
        .copied()
        .find(|&id| {
            let row = ALL[usize::from(id)];
            row.owner() == owner && row.flags.contains(RowFlags::DEFERRAL_BASE)
        })
        .map(RowId)
}

/// The row `id` names.
// Cost: O(1).
#[inline]
pub(crate) fn row(id: RowId) -> &'static PackedRow {
    &ALL[usize::from(id.0)]
}

/// The row a receiver dispatches `method` to, if any (the lookup
/// [`super::try_dispatch`] makes, for tests).
#[cfg(test)]
pub(super) fn lookup(receiver: Receiver, method: Symbol, arity: u8) -> Option<&'static PackedRow> {
    resolve(receiver, method, usize::from(arity)).map(row)
}
