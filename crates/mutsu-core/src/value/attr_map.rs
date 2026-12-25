//! `AttrMap` — the instance-attribute map (ADR-0006 §2.4).
//!
//! Instance attributes used to be a `HashMap<String, Value>`: every lookup
//! hashed the attribute name with SipHash and then `memcmp`'d it, every
//! construction heap-allocated one `String` per attribute, and every
//! `to_map()`/`commit_attrs()` snapshot cloned all of those `String`s again.
//! On `benchmarks/bench-class.raku` that showed up as 5.2% `__memcmp_avx2` plus
//! a large share of the ~20% spent in the allocator.
//!
//! The keys are now [`Symbol`]s: hashing is a `u32` through `FxHashMap`, key
//! comparison is an integer compare, and cloning a key is a `Copy`.
//!
//! To keep the blast radius of the migration sane, `AttrMap` is a newtype whose
//! inherent `get`/`insert`/`contains_key`/`remove`/`entry` accept anything that
//! implements [`AttrKey`] — a `Symbol` (the hot paths, which already hold one)
//! *or* a `&str`/`String` (the many cold construction sites: exception attrs,
//! native-type constructors, introspection). A `&str` key is interned on the
//! spot, so those sites keep their `"literal"` spelling and pay one intern
//! lookup; a `Symbol` key skips interning entirely.

use super::Value;
use crate::symbol::Symbol;
use crate::value::ValueMap;
use rustc_hash::FxHashMap;
use std::collections::HashMap;
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};

/// Anything usable as an attribute key. `Symbol` is the native (hot) form; the
/// string forms intern on the fly for cold call sites.
pub trait AttrKey {
    /// The key as a `Symbol`, interning it if necessary.
    fn into_symbol(self) -> Symbol;
    /// The key as a `Symbol` *if it is already interned*. Lookups use this so a
    /// miss on a never-interned name does not pollute the symbol table.
    fn lookup_symbol(&self) -> Option<Symbol>;
}

impl AttrKey for Symbol {
    #[inline]
    fn into_symbol(self) -> Symbol {
        self
    }
    #[inline]
    fn lookup_symbol(&self) -> Option<Symbol> {
        Some(*self)
    }
}

impl AttrKey for &Symbol {
    #[inline]
    fn into_symbol(self) -> Symbol {
        *self
    }
    #[inline]
    fn lookup_symbol(&self) -> Option<Symbol> {
        Some(**self)
    }
}

impl AttrKey for &str {
    #[inline]
    fn into_symbol(self) -> Symbol {
        Symbol::intern(self)
    }
    #[inline]
    fn lookup_symbol(&self) -> Option<Symbol> {
        Symbol::lookup(self)
    }
}

impl AttrKey for &String {
    #[inline]
    fn into_symbol(self) -> Symbol {
        Symbol::intern(self)
    }
    #[inline]
    fn lookup_symbol(&self) -> Option<Symbol> {
        Symbol::lookup(self)
    }
}

impl AttrKey for String {
    #[inline]
    fn into_symbol(self) -> Symbol {
        Symbol::intern(&self)
    }
    #[inline]
    fn lookup_symbol(&self) -> Option<Symbol> {
        Symbol::lookup(self)
    }
}

/// If `name` is an attribute-twigil variable name — scalar (`!x`/`.x`), array
/// (`@!x`/`@.x`) or hash (`%!x`/`%.x`) — return `(bare attribute name,
/// is_private)`. Excludes the bare `!`/`.` special vars and internal names. The
/// attribute cell stores attributes under the bare name, so all six twigil forms
/// of an attribute resolve to the same cell slot.
///
/// Lives here (rather than on `Interpreter`) so the compiled-code local-slot
/// attribute cache (`CompiledCode::local_attr_key`) can pre-resolve it at
/// compile time and hand the VM a ready `Symbol`.
pub fn attr_twigil_base(name: &str) -> Option<(&str, bool)> {
    // Optional `@`/`%`/`&` sigil, then the `!` (private) / `.` (public) twigil.
    let rest = name
        .strip_prefix('@')
        .or_else(|| name.strip_prefix('%'))
        .or_else(|| name.strip_prefix('&'))
        .unwrap_or(name);
    let (bare, is_private) = if let Some(b) = rest.strip_prefix('!') {
        (b, true)
    } else {
        let b = rest.strip_prefix('.')?;
        (b, false)
    };
    // Attribute names are ordinary identifiers (start alpha/underscore). This
    // filters out `!=`, the bare `!`/`.` special vars, and `__mutsu_` keys.
    match bare.chars().next() {
        Some(c) if c.is_alphabetic() || c == '_' => Some((bare, is_private)),
        _ => None,
    }
}

/// Whether the variable name `sym` spells an attribute twigil form, i.e.
/// [`attr_twigil_base`] answers `Some` for its text. A store or mutating call
/// asks this per execution, so the answer is memoized per symbol instead of
/// re-parsing the name each time.
// Cost: O(1): one atomic load once the symbol has been classified; the first
// ask per symbol parses its text, O(len).
pub fn is_attr_twigil_sym(sym: Symbol) -> bool {
    static TABLE: crate::symbol::SymbolMemo = crate::symbol::SymbolMemo::new();
    TABLE.get(sym, |text| u16::from(attr_twigil_base(text).is_some())) != 0
}

/// Return the variable sigil carried by an attribute twigil. A missing
/// container sigil denotes the scalar form (`$!x`/`$.x`); `@` and `%` retain
/// their container kind. This is separate from [`attr_twigil_base`] because
/// most callers only need privacy, while the instance store must distinguish
/// colliding scalar and container attributes with the same bare name.
pub fn attr_twigil_sigil(name: &str) -> Option<char> {
    let sigil = match name.as_bytes() {
        [b'@', ..] => '@',
        [b'%', ..] => '%',
        [b'&', ..] => '&',
        _ => '$',
    };
    attr_twigil_base(name).map(|_| sigil)
}

/// Attribute under which `Str.WHICH` keeps its invocant (see
/// [`AttrMap::objat_which`]).
pub const OBJAT_STR_PAYLOAD: &str = "__str_which";
/// Marks a user subclass whose instances inherit ObjAt's identity behavior.
pub const OBJAT_SUBCLASS_MARKER: &str = "__objat_subclass";

/// The declared-attribute layout of one composed class (ADR-0121 D2): the
/// storage key of every attribute its instances carry, in MRO order (parents
/// first), and the key -> slot index. Built once per class from the
/// constructor plan and shared by every instance constructed from it.
///
/// A layout is immutable. A class whose shape changes after instances exist
/// (`augment`, a late role composition) gets a NEW layout with a new
/// [`ClassLayout::id`]; the instances already built keep the old one, which
/// stays correct for them.
#[derive(Debug)]
pub struct ClassLayout {
    id: u32,
    keys: Box<[Symbol]>,
    index: FxHashMap<Symbol, u32>,
    /// Bare names some key of this layout qualifies (`Owner\0bare`,
    /// `Owner\0<sigil>bare`): a private attribute declared in both a parent
    /// and a child, or a sigil-colliding one. Which key an access to such a
    /// name picks depends on the running method's owner, so a per-site cache
    /// keyed by layout alone must not remember it.
    qualified_bares: rustc_hash::FxHashSet<Symbol>,
    /// Bare names some key of this layout holds under `<sigil>bare` (a
    /// sigil-colliding declaration). The sigil key outranks the bare key, so
    /// a site cache must not remember either for these names.
    sigil_keyed_bares: rustc_hash::FxHashSet<Symbol>,
    /// What a scalar store into each declared slot has to check, by slot (see
    /// [`super::AttrStoreKind`]). Empty until [`Self::with_store_kinds`] sets
    /// it, which reads as "decline" for every slot.
    store_kinds: Box<[super::AttrStoreKind]>,
    /// Whether a declared slot is the backing store of an Array/Hash
    /// subclass (`array_storage` / `hash_storage`); see
    /// [`Self::declares_container_storage`].
    container_storage: bool,
    /// Whether the class does `Iterable`; see [`Self::is_iterable`].
    iterable: bool,
}

impl ClassLayout {
    /// This layout with the per-slot [`super::AttrStoreKind`]s of its
    /// declared attributes, in key order. A kind list that does not cover
    /// every slot is ignored (every slot then declines).
    // Cost: O(n), n = slots.
    pub fn with_store_kinds(mut self, kinds: Vec<super::AttrStoreKind>) -> Self {
        if kinds.len() == self.keys.len() {
            self.store_kinds = kinds.into_boxed_slice();
        }
        self
    }

    /// This layout, of a class that does `Iterable` or not.
    // Cost: O(1).
    pub fn with_iterable(mut self, iterable: bool) -> Self {
        self.iterable = iterable;
        self
    }

    /// Whether an instance iterates in list context, so that a `$` container
    /// around it makes a difference (`f($obj)` against `f(OBJ.new)`).
    // Cost: O(1).
    #[inline]
    pub fn is_iterable(&self) -> bool {
        self.iterable
    }

    /// The store kind of declared slot `slot`; `Decline` when none was set.
    // Cost: O(1).
    #[inline]
    pub fn store_kind(&self, slot: usize) -> super::AttrStoreKind {
        self.store_kinds
            .get(slot)
            .copied()
            .unwrap_or(super::AttrStoreKind::Decline)
    }

    /// A layout over `keys`, in order. A key listed twice keeps its first
    /// slot.
    pub fn new(keys: impl IntoIterator<Item = Symbol>) -> Self {
        static NEXT_ID: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(1);
        let mut ordered = Vec::new();
        let mut index = FxHashMap::default();
        let mut qualified_bares = rustc_hash::FxHashSet::default();
        let mut sigil_keyed_bares = rustc_hash::FxHashSet::default();
        for key in keys {
            if let std::collections::hash_map::Entry::Vacant(e) = index.entry(key) {
                e.insert(ordered.len() as u32);
                ordered.push(key);
                if let Some((_, rest)) = key.as_str().split_once('\0') {
                    let bare = rest.strip_prefix(['$', '@', '%', '&']).unwrap_or(rest);
                    qualified_bares.insert(Symbol::intern(bare));
                } else if let Some(bare) = key.as_str().strip_prefix(['$', '@', '%', '&']) {
                    sigil_keyed_bares.insert(Symbol::intern(bare));
                }
            }
        }
        let container_storage = index.contains_key(&crate::symbol::wk::array_storage())
            || index.contains_key(&crate::symbol::wk::hash_storage());
        Self {
            id: NEXT_ID.fetch_add(1, std::sync::atomic::Ordering::Relaxed),
            container_storage,
            iterable: false,
            keys: ordered.into_boxed_slice(),
            index,
            qualified_bares,
            sigil_keyed_bares,
            store_kinds: Box::default(),
        }
    }

    /// The slot a per-site cache may remember for an access to the attribute
    /// `bare` that resolved to storage key `key`, or `None` when the choice of
    /// `key` could differ for another access through the same site on this
    /// layout.
    ///
    /// The key resolution tries, in order, the owner-qualified private keys
    /// (private access only), `bare`, and the sigil-prefixed key. A cached slot
    /// is only sound if every candidate ranked above `key` can never be a
    /// declared slot of this layout: a declared slot that is merely absent now
    /// could be filled later and would then win. Candidates in the undeclared
    /// overflow are the caller's to rule out, per access (see
    /// [`AttrMap::has_undeclared`]).
    // Cost: O(1).
    pub fn site_cacheable_slot(
        &self,
        key: Symbol,
        bare: Symbol,
        is_private: bool,
    ) -> Option<usize> {
        let slot = self.slot_of(key)?;
        if is_private && self.qualified_bares.contains(&bare) {
            return None;
        }
        if self.sigil_keyed_bares.contains(&bare) {
            return None;
        }
        if key != bare && self.slot_of(bare).is_some() {
            return None;
        }
        (slot <= u32::MAX as usize).then_some(slot)
    }

    /// The storage key of declared slot `slot`.
    #[inline]
    pub fn key_at(&self, slot: usize) -> Symbol {
        self.keys[slot]
    }

    /// This layout's identity: distinct for every layout ever built, so a
    /// cache keyed by it can never confuse two class shapes.
    #[inline]
    pub fn id(&self) -> u32 {
        self.id
    }

    /// The slot of `key`, if the layout declares it.
    // Cost: O(1), one hash probe of an interned id.
    #[inline]
    pub fn slot_of(&self, key: Symbol) -> Option<usize> {
        self.index.get(&key).map(|&i| i as usize)
    }

    /// Whether a declared slot can hold an Array/Hash subclass's backing
    /// store. With no such slot, an instance holds one only in its
    /// undeclared overflow ([`AttrMap::has_undeclared`]).
    // Cost: O(1).
    #[inline]
    pub fn declares_container_storage(&self) -> bool {
        self.container_storage
    }

    /// Number of declared slots.
    #[inline]
    pub fn len(&self) -> usize {
        self.keys.len()
    }

    /// Whether no slot is declared.
    #[inline]
    pub fn is_empty(&self) -> bool {
        self.keys.is_empty()
    }
}

/// The attribute map of an instance: `Symbol -> Value`.
///
/// An instance built from a class's constructor plan carries that class's
/// [`ClassLayout`]: its declared attributes live in `slots` (one per layout
/// key, `None` while the attribute is absent), and anything else -- an
/// attribute of a builtin base the registry does not know, an internal
/// marker -- lives in `extra`. A map with no layout keeps everything in
/// `extra`, which is exactly the old representation.
///
/// Every operation stays key-based, so callers are unaffected by where a key
/// lives. What changes observably is iteration order: slots in declaration
/// order first, then `extra`. (The hash order it replaces was arbitrary.)
#[derive(Debug, Default)]
pub struct AttrMap {
    layout: Option<Arc<ClassLayout>>,
    slots: super::attr_slots::SlotBuf,
    extra: super::attr_extra::ExtraMap,
    /// The declared slots that hold only what construction seeded them with
    /// and that nothing has stored into or read since (`nqp::attrinited`,
    /// ADR-0121 D4). See [`PristineSlots`].
    pristine: PristineSlots,
    /// The `@`/`%` slots a twiddled `clone` left sharing a container with
    /// another object; see `src/value/attr_detach.rs`.
    detach: super::attr_detach::DetachBits,
}

/// One bit per declared slot: set while the slot holds only the value
/// construction seeded it with (`has $.x` with no initializer and no
/// argument, an empty `@`/`%`, every slot of an `nqp::create`d object), and
/// cleared for good by the first store into the slot or the first user-level
/// read of it.
///
/// That is rakudo's notion of an initialized attribute. MoarVM leaves such a
/// slot null and vivifies its container on the first `getattr`, so
/// `nqp::attrinited` is false exactly until something stores into the slot
/// or reads it. mutsu seeds the slot eagerly (every reader sees the
/// vivified value), so the "still null" state is kept on the side here.
///
/// A read only holds the map's read lock, so the bits are atomics: clearing
/// one is a relaxed `fetch_and`, taken only when the bit is still set.
/// Slots past the first 64 live in `hi`, allocated only for a class that
/// declares that many attributes.
#[derive(Debug, Default)]
struct PristineSlots {
    lo: AtomicU64,
    hi: Option<Box<[AtomicU64]>>,
}

impl Clone for AttrMap {
    /// Field by field: a class's slot template is cloned once per object it
    /// constructs (#22816).
    // Cost: O(slots + extra).
    #[inline]
    fn clone(&self) -> Self {
        Self {
            layout: self.layout.clone(),
            slots: self.slots.clone(),
            extra: self.extra.clone(),
            pristine: self.pristine.clone(),
            detach: self.detach.clone(),
        }
    }
}

impl Clone for PristineSlots {
    #[inline]
    fn clone(&self) -> Self {
        Self {
            lo: AtomicU64::new(self.lo.load(Ordering::Relaxed)),
            hi: self.hi.as_ref().map(|hi| {
                hi.iter()
                    .map(|w| AtomicU64::new(w.load(Ordering::Relaxed)))
                    .collect()
            }),
        }
    }
}

impl PristineSlots {
    /// The word holding `slot`'s bit and the bit's mask, `None` for a slot
    /// past what `hi` was sized for (never set, so never pristine).
    #[inline]
    fn word(&self, slot: usize) -> Option<(&AtomicU64, u64)> {
        let mask = 1u64 << (slot % 64);
        match slot / 64 {
            0 => Some((&self.lo, mask)),
            w => self.hi.as_ref()?.get(w - 1).map(|word| (word, mask)),
        }
    }

    // Cost: O(1); O(s / 64) the first time a slot past 64 is set, s = slots.
    fn set(&mut self, slot: usize, slots: usize) {
        if slot >= 64 && self.hi.is_none() {
            self.hi = Some(
                (0..slots.div_ceil(64) - 1)
                    .map(|_| AtomicU64::new(0))
                    .collect(),
            );
        }
        if let Some((word, mask)) = self.word(slot) {
            word.fetch_or(mask, Ordering::Relaxed);
        }
    }

    // Cost: O(1).
    #[inline]
    fn get(&self, slot: usize) -> bool {
        self.word(slot)
            .is_some_and(|(word, mask)| word.load(Ordering::Relaxed) & mask != 0)
    }

    /// Clear `slot`'s bit. Only a load when it is already clear, which is the
    /// state of nearly every slot of nearly every object.
    // Cost: O(1).
    #[inline]
    fn clear(&self, slot: usize) {
        if let Some((word, mask)) = self.word(slot)
            && word.load(Ordering::Relaxed) & mask != 0
        {
            word.fetch_and(!mask, Ordering::Relaxed);
        }
    }

    // Cost: O(s / 64), s = slots.
    fn clear_all(&mut self) {
        *self.lo.get_mut() = 0;
        self.hi = None;
    }
}

impl PartialEq for AttrMap {
    /// Map equality: the same keys with equal values, wherever they live.
    fn eq(&self, other: &Self) -> bool {
        self.len() == other.len() && self.iter().all(|(k, v)| other.get(*k) == Some(v))
    }
}

/// A view of one key of an [`AttrMap`], the `hash_map::Entry` subset callers
/// use: a declared slot, or an entry of the undeclared overflow.
pub enum AttrEntry<'a> {
    Slot(&'a mut Option<Value>),
    Extra(std::collections::hash_map::Entry<'a, Symbol, Value>),
}

impl<'a> AttrEntry<'a> {
    pub fn or_insert(self, value: Value) -> &'a mut Value {
        match self {
            AttrEntry::Slot(slot) => slot.get_or_insert(value),
            AttrEntry::Extra(e) => e.or_insert(value),
        }
    }

    pub fn or_insert_with(self, f: impl FnOnce() -> Value) -> &'a mut Value {
        match self {
            AttrEntry::Slot(slot) => slot.get_or_insert_with(f),
            AttrEntry::Extra(e) => e.or_insert_with(f),
        }
    }
}

impl AttrMap {
    /// Release this map's values for a dying object whose node is kept for
    /// reuse (ADR-22816 D1/D2), answering the layout key its node is filed
    /// under. `None`, with nothing released, unless the map has a layout,
    /// inline slots and no undeclared attribute.
    // Cost: O(slots).
    pub(super) fn retire_for_reuse(&mut self) -> Option<usize> {
        let key = Arc::as_ptr(self.layout.as_ref()?) as usize;
        if !self.extra.is_empty() || !self.slots.release_inline_values() {
            return None;
        }
        Some(key)
    }

    /// The layout key [`Self::retire_for_reuse`] files a node under, for a
    /// template whose nodes may be reused: `None` for one that could not be.
    // Cost: O(1).
    #[inline]
    pub(super) fn reuse_key(&self) -> Option<usize> {
        let layout = self.layout.as_ref()?;
        (self.extra.is_empty() && matches!(self.slots, super::attr_slots::SlotBuf::Inline { .. }))
            .then_some(Arc::as_ptr(layout) as usize)
    }

    /// Make a retired map (same layout as `template`, every slot `None`) a
    /// copy of `template` (ADR-22816 D4).
    // Cost: O(slots).
    #[inline]
    pub(super) fn refill_from(&mut self, template: &AttrMap) {
        debug_assert_eq!(self.reuse_key(), template.reuse_key());
        self.slots.refill_inline_from(&template.slots);
        self.pristine = template.pristine.clone();
        self.detach = template.detach.clone();
    }

    pub fn new() -> Self {
        Self::default()
    }

    /// An empty layout-less map with room for `n` keys, so a builder that
    /// knows its key count (`MatchNode::materialize_map`) does not rehash as
    /// it fills.
    // Cost: O(n), n = the reserved capacity.
    pub fn with_capacity(n: usize) -> Self {
        Self {
            extra: super::attr_extra::ExtraMap::with_capacity(n),
            ..Self::default()
        }
    }

    /// An empty map over `layout`: every declared slot present but absent.
    pub fn with_layout(layout: Arc<ClassLayout>) -> Self {
        Self {
            slots: super::attr_slots::SlotBuf::absent(layout.len()),
            layout: Some(layout),
            extra: Default::default(),
            pristine: PristineSlots::default(),
            detach: Default::default(),
        }
    }

    /// [`Self::insert_seed`] into declared slot `slot` of this map's layout.
    // Cost: O(1).
    #[inline]
    pub fn insert_seed_at_slot(&mut self, slot: usize, value: Value) {
        self.slots[slot] = Some(value);
        let len = self.slots.len();
        self.pristine.set(slot, len);
    }

    /// Store `value` as `key`'s construction seed: the value an attribute
    /// with no initializer and no argument starts with. Until something
    /// stores into it or reads it, the slot reports as not initialized
    /// ([`Self::is_inited`]). A key outside the layout is stored as by
    /// [`Self::insert`].
    // Cost: O(1).
    pub fn insert_seed<K: AttrKey>(&mut self, key: K, value: Value) {
        let sym = key.into_symbol();
        match self.slot_index(sym) {
            Some(slot) => {
                self.slots[slot] = Some(value);
                let len = self.slots.len();
                self.pristine.set(slot, len);
            }
            None => {
                self.extra.insert(sym, value);
            }
        }
    }

    /// Mark every present declared slot as holding only its seed: what an
    /// `nqp::create`d object, which runs no initializer at all, starts with.
    // Cost: O(s), s = declared slots.
    pub fn mark_all_seeded(&mut self) {
        let len = self.slots.len();
        for slot in 0..len {
            if self.slots[slot].is_some() {
                self.pristine.set(slot, len);
            }
        }
    }

    /// `nqp::attrinited`: whether `key` is present and something has stored
    /// into it or read it since construction seeded it (see
    /// [`PristineSlots`]). An undeclared key counts as initialized when
    /// present: it only exists because something stored it.
    // Cost: O(1).
    pub fn is_inited<K: AttrKey>(&self, key: K) -> bool {
        let Some(sym) = key.lookup_symbol() else {
            return false;
        };
        match self.slot_index(sym) {
            Some(slot) => self.slots[slot].is_some() && !self.pristine.get(slot),
            None => self.extra.contains_key(&sym),
        }
    }

    /// [`Self::get`] for a user-level read of the attribute (`$!x` in a
    /// method, an accessor, `nqp::getattr`): like MoarVM's vivification of a
    /// null slot on `getattr`, the read makes the attribute initialized.
    // Cost: O(1).
    #[inline]
    pub fn get_vivify<K: AttrKey>(&self, key: K) -> Option<&Value> {
        let sym = key.lookup_symbol()?;
        match self.slot_index(sym) {
            Some(slot) => self.slot_vivify(slot),
            None => self.extra.get(&sym),
        }
    }

    /// [`Self::slot`] for a user-level read; see [`Self::get_vivify`].
    // Cost: O(1).
    #[inline]
    pub fn slot_vivify(&self, slot: usize) -> Option<&Value> {
        let value = self.slots.get(slot)?.as_ref()?;
        self.pristine.clear(slot);
        Some(value)
    }

    /// Store `value` under `key` as a transformation of what the slot
    /// already holds (a coercion, element-type tagging of a seeded container)
    /// rather than a new store: a seeded slot stays seeded. A construction
    /// pass that rewrites every attribute uses this, so it does not erase the
    /// difference between an attribute that was given a value and one that
    /// was not.
    // Cost: O(1).
    pub fn rewrite<K: AttrKey>(&mut self, key: K, value: Value) {
        let sym = key.into_symbol();
        match self.slot_index(sym) {
            Some(slot) => self.slots[slot] = Some(value),
            None => {
                self.extra.insert(sym, value);
            }
        }
    }

    /// The layout this map's declared attributes are laid out by, if any.
    #[inline]
    pub fn layout(&self) -> Option<&Arc<ClassLayout>> {
        self.layout.as_ref()
    }

    /// Whether any attribute lives outside the layout's declared slots.
    ///
    /// The `__mutsu_bound_attr::<name>` marker a `$!name := VALUE` leaves
    /// (`nqp::isrwcont` state) is not an attribute: no access can resolve to
    /// it in place of a declared slot's key, so it does not count. Without
    /// this, one bind turned every per-site attribute cache of the instance
    /// off for good.
    // Cost: O(1) when nothing lives outside the slots; O(e) otherwise,
    // e = undeclared keys.
    #[inline]
    pub fn has_undeclared(&self) -> bool {
        !self.extra.is_empty() && self.has_undeclared_attr_key()
    }

    #[inline(never)]
    fn has_undeclared_attr_key(&self) -> bool {
        let marker = crate::meta_ns::MetaNs::BoundAttr.prefix();
        self.extra
            .keys()
            .any(|key| !key.as_str().starts_with(marker))
    }

    /// The value in declared slot `slot`, `None` when absent. A caller that
    /// resolved `slot` against [`Self::layout`] reads it with no hashing.
    // Cost: O(1).
    #[inline]
    pub fn slot(&self, slot: usize) -> Option<&Value> {
        self.slots.get(slot).and_then(Option::as_ref)
    }

    /// Mutable form of [`Self::slot`].
    #[inline]
    pub fn slot_mut(&mut self, slot: usize) -> Option<&mut Value> {
        self.pristine.clear(slot);
        self.slots.get_mut(slot).and_then(Option::as_mut)
    }

    #[inline]
    fn slot_index(&self, sym: Symbol) -> Option<usize> {
        self.layout.as_ref().and_then(|l| l.slot_of(sym))
    }

    #[inline]
    pub fn get<K: AttrKey>(&self, key: K) -> Option<&Value> {
        let sym = key.lookup_symbol()?;
        match self.slot_index(sym) {
            Some(slot) => self.slots[slot].as_ref(),
            None => self.extra.get(&sym),
        }
    }

    /// Whether `class_name` is `ObjAt`, `ValueObjAt` or a role mixin over one
    /// (`ValueObjAt+{R}` after `$which does R` reblessed it in place): the
    /// object keeps the identity attributes [`Self::objat_which`] reads.
    // Cost: O(1).
    pub fn is_objat_class_name(class_name: &str) -> bool {
        matches!(class_name, "ObjAt" | "ValueObjAt")
            || class_name.starts_with("ObjAt+{")
            || class_name.starts_with("ValueObjAt+{")
    }

    // Cost: O(1).
    pub fn is_objat_instance(&self, class_name: &str) -> bool {
        Self::is_objat_class_name(class_name) || self.get(OBJAT_SUBCLASS_MARKER).is_some()
    }

    /// The identity text of an `ObjAt` / `ValueObjAt` instance. `Str.WHICH`
    /// stores its invocant under [`OBJAT_STR_PAYLOAD`] (shared, O(1)) instead of
    /// a pre-rendered `Str|...` key, so the text is assembled here, only when
    /// something actually reads it; every other ObjAt carries a `WHICH` Str.
    // Cost: O(n), n = chars of the identity text.
    pub fn objat_which(&self) -> Option<String> {
        if let Some(payload) = self.get(crate::sym!(OBJAT_STR_PAYLOAD)) {
            return Some(format!("Str|{}", payload.string_value_cow()));
        }
        self.get(crate::sym!("WHICH")).map(|v| v.to_string_value())
    }

    #[inline]
    pub fn get_mut<K: AttrKey>(&mut self, key: K) -> Option<&mut Value> {
        let sym = key.lookup_symbol()?;
        match self.slot_index(sym) {
            Some(slot) => {
                self.pristine.clear(slot);
                self.slots[slot].as_mut()
            }
            None => self.extra.get_mut(&sym),
        }
    }

    #[inline]
    pub fn contains_key<K: AttrKey>(&self, key: K) -> bool {
        self.get(key).is_some()
    }

    /// [`Self::insert`] into declared slot `slot` of this map's layout (the
    /// caller resolved the key against the same layout).
    // Cost: O(1).
    #[inline]
    pub fn insert_at_slot(&mut self, slot: usize, value: Value) -> Option<Value> {
        self.pristine.clear(slot);
        self.slots[slot].replace(value)
    }

    /// Room for `n` more undeclared attributes, for a caller about to insert
    /// that many.
    // Cost: O(u + n), u = undeclared attributes.
    pub fn reserve_undeclared(&mut self, n: usize) {
        self.extra.reserve(n);
    }

    #[inline]
    pub fn insert<K: AttrKey>(&mut self, key: K, value: Value) -> Option<Value> {
        let sym = key.into_symbol();
        match self.slot_index(sym) {
            Some(slot) => {
                self.pristine.clear(slot);
                self.slots[slot].replace(value)
            }
            None => self.extra.insert(sym, value),
        }
    }

    #[inline]
    pub fn remove<K: AttrKey>(&mut self, key: K) -> Option<Value> {
        let sym = key.lookup_symbol()?;
        match self.slot_index(sym) {
            Some(slot) => {
                self.pristine.clear(slot);
                self.slots[slot].take()
            }
            None => self.extra.remove(&sym),
        }
    }

    #[inline]
    pub fn entry<K: AttrKey>(&mut self, key: K) -> AttrEntry<'_> {
        let key = key.into_symbol();
        match self.slot_index(key) {
            Some(slot) => {
                self.pristine.clear(slot);
                AttrEntry::Slot(&mut self.slots[slot])
            }
            None => AttrEntry::Extra(self.extra.entry(key)),
        }
    }

    /// Number of attributes present.
    // Cost: O(s), s = declared slots.
    pub fn len(&self) -> usize {
        self.slots.iter().filter(|v| v.is_some()).count() + self.extra.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.extra.is_empty() && self.slots.iter().all(Option::is_none)
    }

    pub fn clear(&mut self) {
        self.slots.iter_mut().for_each(|v| *v = None);
        self.extra.clear();
        self.pristine.clear_all();
        self.detach.clear_all();
    }

    /// Mark the declared slot `key` as sharing its container with another
    /// object after a twiddled `clone` (#19617). A no-op for an undeclared key.
    // Cost: O(1).
    pub fn mark_detach_on_store<K: AttrKey>(&self, key: K) {
        if let Some(slot) = key.lookup_symbol().and_then(|s| self.slot_index(s)) {
            self.detach.set(slot);
        }
    }

    /// Whether any slot carries a detach mark (see
    /// [`Self::take_detach_on_store`]), leaving the marks as they are.
    // Cost: O(1).
    pub fn any_detach_on_store(&self) -> bool {
        self.detach.any()
    }

    /// Clear `key`'s detach mark and say whether it was set: when it was, a
    /// whole assignment stores a fresh container instead of refilling the
    /// shared one.
    // Cost: O(1).
    pub fn take_detach_on_store<K: AttrKey>(&self, key: K) -> bool {
        key.lookup_symbol()
            .and_then(|s| self.slot_index(s))
            .is_some_and(|slot| self.detach.take(slot))
    }

    /// This map's attributes laid out by `layout`: every present key moves
    /// to `layout`'s slot for it, keeping its pristine and detach marks, or
    /// to the undeclared part when `layout` does not declare it. Used when
    /// an object changes class in place (`$obj does R`, `obj but R`), so the
    /// mixin type's own layout serves its role attributes too.
    // Cost: O(s + e), s = declared slots, e = undeclared keys.
    pub fn relayout(&self, layout: Arc<ClassLayout>) -> AttrMap {
        let mut out = AttrMap::with_layout(layout);
        let len = out.slots.len();
        let old_keys: &[Symbol] = self.layout.as_ref().map_or(&[], |l| &l.keys);
        for (old_slot, (key, value)) in old_keys.iter().zip(self.slots.iter()).enumerate() {
            let Some(value) = value else {
                continue;
            };
            match out.slot_index(*key) {
                Some(slot) => {
                    out.slots[slot] = Some(value.clone());
                    if self.pristine.get(old_slot) {
                        out.pristine.set(slot, len);
                    }
                    if self.detach.get(old_slot) {
                        out.detach.set(slot);
                    }
                }
                None => {
                    out.extra.insert(*key, value.clone());
                }
            }
        }
        for (key, value) in self.extra.iter() {
            match out.slot_index(*key) {
                Some(slot) => out.slots[slot] = Some(value.clone()),
                None => {
                    out.extra.insert(*key, value.clone());
                }
            }
        }
        out
    }

    /// The present attributes: declared slots in layout order, then the
    /// undeclared ones.
    pub fn iter(&self) -> impl Iterator<Item = (&Symbol, &Value)> + '_ {
        let keys: &[Symbol] = self.layout.as_ref().map_or(&[], |l| &l.keys);
        keys.iter()
            .zip(self.slots.iter())
            .filter_map(|(k, v)| v.as_ref().map(|v| (k, v)))
            .chain(self.extra.iter())
    }

    #[inline]
    pub fn keys(&self) -> impl Iterator<Item = &Symbol> + '_ {
        self.iter().map(|(k, _)| k)
    }

    #[inline]
    pub fn values(&self) -> impl Iterator<Item = &Value> + '_ {
        self.iter().map(|(_, v)| v)
    }

    pub fn values_mut(&mut self) -> impl Iterator<Item = &mut Value> + '_ {
        self.slots
            .iter_mut()
            .filter_map(Option::as_mut)
            .chain(self.extra.values_mut())
    }

    /// Assign into the slot at `key`, writing *through* an existing
    /// `ContainerRef` cell (a `:=`-bound attribute) instead of replacing the
    /// entry — the attribute-map analogue of `Value::hash_insert_through`, which
    /// does the same for the `Value::Hash` element map.
    pub fn insert_through<K: AttrKey + Copy>(&mut self, key: K, val: Value) {
        match self.get_mut(key) {
            Some(slot) => Value::assign_element_slot(slot, val),
            None => {
                self.insert(key, val);
            }
        }
    }

    /// The boxed-word before-image of this map; see [`AttrBits`].
    pub fn bits_image(&self) -> AttrBits {
        AttrBits(self.iter().map(|(k, v)| (*k, v.nanbox_bits())).collect())
    }
}

/// The boxed-word image of an [`AttrMap`] — the before-image a delta commit
/// diffs against (see [`super::InstanceAttrs::commit_attrs_delta`]).
///
/// Why not just keep a cloned `AttrMap` as the before-image: cloning the map
/// clones every `Value`, which for the pointer variants means a refcount bump
/// per attribute on a path that already pays one full clone (the working copy
/// handed to the native method). The *only* question the diff asks of the
/// before-image is "is the value still the same boxed word", and that is one
/// `u64` per key — no `Value` clones, one allocation.
///
/// Safe against address reuse (an ABA on a pointer variant) because the
/// working copy the handler holds keeps every snapshotted value alive until the
/// commit: the addresses in here cannot be recycled in between.
#[derive(Default)]
pub struct AttrBits(FxHashMap<Symbol, u64>);

impl AttrBits {
    /// The boxed word `key` held when the image was taken, or `None` if the key
    /// was absent. Equal bits mean the entry was never touched.
    #[inline]
    pub fn bits(&self, key: Symbol) -> Option<u64> {
        self.0.get(&key).copied()
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.0.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    #[inline]
    pub fn keys(&self) -> std::collections::hash_map::Keys<'_, Symbol, u64> {
        self.0.keys()
    }
}

impl Extend<(Symbol, Value)> for AttrMap {
    fn extend<T: IntoIterator<Item = (Symbol, Value)>>(&mut self, iter: T) {
        for (k, v) in iter {
            self.insert(k, v);
        }
    }
}

impl FromIterator<(Symbol, Value)> for AttrMap {
    fn from_iter<T: IntoIterator<Item = (Symbol, Value)>>(iter: T) -> Self {
        Self {
            extra: iter.into_iter().collect(),
            ..Self::default()
        }
    }
}

impl FromIterator<(String, Value)> for AttrMap {
    fn from_iter<T: IntoIterator<Item = (String, Value)>>(iter: T) -> Self {
        iter.into_iter()
            .map(|(k, v)| (Symbol::intern(&k), v))
            .collect()
    }
}

impl<'a> FromIterator<(&'a str, Value)> for AttrMap {
    fn from_iter<T: IntoIterator<Item = (&'a str, Value)>>(iter: T) -> Self {
        iter.into_iter()
            .map(|(k, v)| (Symbol::intern(k), v))
            .collect()
    }
}

/// Keeps a declared slot's `(key, value)` when the slot is present.
type PresentSlot = fn((Symbol, Option<Value>)) -> Option<(Symbol, Value)>;

impl IntoIterator for AttrMap {
    type Item = (Symbol, Value);
    type IntoIter = std::iter::Chain<
        std::iter::FilterMap<
            std::iter::Zip<std::vec::IntoIter<Symbol>, std::vec::IntoIter<Option<Value>>>,
            PresentSlot,
        >,
        std::collections::hash_map::IntoIter<Symbol, Value>,
    >;
    fn into_iter(self) -> Self::IntoIter {
        let keys: Vec<Symbol> = self
            .layout
            .as_ref()
            .map_or_else(Vec::new, |l| l.keys.to_vec());
        let present: PresentSlot = |(k, v)| v.map(|v| (k, v));
        keys.into_iter()
            .zip(self.slots.into_vec())
            .filter_map(present)
            .chain(self.extra.into_table())
    }
}

impl<'a> IntoIterator for &'a AttrMap {
    type Item = (&'a Symbol, &'a Value);
    type IntoIter = Box<dyn Iterator<Item = (&'a Symbol, &'a Value)> + 'a>;
    fn into_iter(self) -> Self::IntoIter {
        Box::new(self.iter())
    }
}

/// Hasher-agnostic: the cold construction sites build their attribute map with
/// whichever `String`-keyed map is handy (std's, [`ValueMap`]'s seeded fast
/// hasher, `FxHashMap`), and all of them intern into the same `Symbol` keys here.
impl<S: std::hash::BuildHasher> From<HashMap<String, Value, S>> for AttrMap {
    fn from(map: HashMap<String, Value, S>) -> Self {
        map.into_iter().collect()
    }
}

impl From<&AttrMap> for ValueMap {
    fn from(map: &AttrMap) -> Self {
        map.iter().map(|(k, v)| (k.resolve(), v.clone())).collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn str_and_symbol_keys_agree() {
        let mut m = AttrMap::new();
        m.insert("alpha", Value::int(1));
        assert!(m.contains_key(crate::sym!("alpha")));
        assert_eq!(m.get("alpha"), m.get(crate::sym!("alpha")));
        assert_eq!(m.iter().count(), 1);
    }

    #[test]
    fn missing_str_key_does_not_intern() {
        let m = AttrMap::new();
        // A never-interned name must miss without creating a symbol for it.
        assert!(m.get("attr_map_never_interned_name_xyz").is_none());
        assert!(Symbol::lookup("attr_map_never_interned_name_xyz").is_none());
    }

    #[test]
    fn from_string_hashmap_roundtrips() {
        let mut src: ValueMap = ValueMap::default();
        src.insert("beta".to_string(), Value::int(7));
        let m: AttrMap = src.into();
        assert_eq!(m.get("beta"), Some(&Value::int(7)));
    }
}
