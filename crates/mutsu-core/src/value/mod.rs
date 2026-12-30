use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::ops::{Deref, DerefMut};
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex, OnceLock, RwLock};

use crate::ast::{ParamDef, Stmt};
use crate::env::Env;
use crate::gc::Gc;
use crate::opcode::{CompiledCode, CompiledFns};
use crate::symbol::Symbol;
use num_bigint::BigInt as NumBigInt;
use num_traits::{Signed, ToPrimitive, Zero};
/// Global set tracking consumed LazyList instances (gather-based Seqs, and —
/// via [`claim_lazy_seq_touch`] — a finite `.lazy`-tagged Seq).
static CONSUMED_LAZYLISTS: OnceLock<Mutex<Vec<crate::gc::WeakGc<LazyList>>>> = OnceLock::new();

fn consumed_lazylists() -> &'static Mutex<Vec<crate::gc::WeakGc<LazyList>>> {
    CONSUMED_LAZYLISTS.get_or_init(|| Mutex::new(Vec::new()))
}

/// Mark a LazyList (from gather, or a finite `.lazy` Seq) as consumed.
pub fn lazylist_consume(gc_ptr: &crate::gc::Gc<LazyList>) -> bool {
    let mut list = consumed_lazylists().lock().unwrap();
    let target_ptr = crate::gc::Gc::as_ptr(gc_ptr);
    list.retain(|w| w.strong_count() > 0);
    for w in list.iter() {
        if w.as_ptr() == target_ptr {
            return false; // already consumed
        }
    }
    list.push(crate::gc::Gc::downgrade(gc_ptr));
    true
}

/// Check if a LazyList has been consumed.
pub fn lazylist_is_consumed(gc_ptr: &crate::gc::Gc<LazyList>) -> bool {
    let list = consumed_lazylists().lock().unwrap();
    let target_ptr = crate::gc::Gc::as_ptr(gc_ptr);
    list.iter().any(|w| w.as_ptr() == target_ptr)
}

/// Claim a single-pass `.lazy` Seq's one materializing touch.
///
/// `.lazy` on an already-finite source (`(1..5).lazy`, `(1,2,3).lazy`) is
/// stored as a `LazyList` whose `cache` is pre-filled and which carries no
/// generator at all (`is_cache_only`) plus the `lazy` prefix/method marker
/// (`is_lazy_marked`) — the same shape `docs/seq-single-pass-consumption.md`
/// describes for an uncached `Value::Seq`, just represented as a `LazyList`
/// instead so the array-assign laziness-preserving machinery
/// (`__mutsu_preserve_lazy_on_array_assign`) can see it. Left untracked, every
/// forcing method read it as if `.cache` had been called, so `$s.eager`
/// answered correctly-but-repeatably instead of throwing `X::Seq::Consumed`
/// on a second read (#9789).
///
/// A LazyList in this exact shape is single-pass like any other Seq: the
/// first `seq_consumes` touch claims it here, and a second throws.
/// Two shapes are exempt: a genuinely infinite/lazy source (still pulling
/// on demand, so not `is_cache_only`) is guarded by `X::Cannot::Lazy`
/// instead; and an explicit `.cache` call already re-tagged the list
/// `is_cached_no_sink` ([`LazyList::cache_lazy_view`], which a `.lazy`-marked
/// list reaches too since `is_lazy_marked` alone makes `is_genuinely_lazy`
/// true) — that IS the raku-visible "add `.cache`" fix a `X::Seq::Consumed`
/// message suggests, so it must actually grant multi-pass reads.
pub fn claim_lazy_seq_touch(list: &crate::gc::Gc<LazyList>) -> Result<(), RuntimeError> {
    if list.is_cache_only()
        && list.is_lazy_marked()
        && !list.is_cached_no_sink()
        && !lazylist_consume(list)
    {
        return Err(seq_consumed_error());
    }
    Ok(())
}

/// Build a structured X::Seq::Consumed error.
pub fn seq_consumed_error() -> RuntimeError {
    seq_consumed_error_for("Seq")
}

/// Whether `err` is an `X::Seq::Consumed`, as [`seq_consumed_error_for`] builds.
// Cost: O(1).
pub fn is_seq_consumed_error(err: &RuntimeError) -> bool {
    matches!(
        err.exception.as_deref().map(Value::view),
        Some(ValueView::Instance { class_name, .. }) if class_name == crate::sym!("X::Seq::Consumed")
    )
}

/// Build a structured X::Seq::Consumed error naming the consumed type
/// (e.g. "Seq", "HyperSeq", "RaceSeq").
pub fn seq_consumed_error_for(type_name: &str) -> RuntimeError {
    let msg = crate::word_wrap::naive_word_wrap(
        &format!(
            "The iterator of this {type_name} is already in use/consumed by another {type_name} \
             (you might solve this by adding .cache on usages of the {type_name}, or by \
             assigning the {type_name} into an array)"
        ),
        72,
    );
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    attrs.insert(
        "kind".to_string(),
        Value::Package(crate::symbol::Symbol::intern(type_name)),
    );
    let ex = Value::make_instance(crate::sym!("X::Seq::Consumed"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// Shared mutable attribute storage for Proxy subclasses.
/// The attribute store of a `Proxy` subclass instance (`class AP is Proxy
/// { has $!x }`): the same shared cell an ordinary instance carries, so the
/// subclass's methods read and write `$!x` on it in place (#14259).
pub type ProxySubclassAttrs = crate::gc::Gc<InstanceAttrs>;

/// A fresh attribute store for a `Proxy` subclass instance of `class_name`.
// Cost: O(1) plus the map move.
pub fn proxy_subclass_attrs(class_name: Symbol, attributes: AttrMap) -> ProxySubclassAttrs {
    crate::gc::Gc::new(InstanceAttrs::new(
        class_name,
        attributes,
        next_instance_id(),
        false,
    ))
}

/// The mutable state attached to a [`ValueRepr::Mixin`].
///
/// `overrides` is composition metadata: type/method overrides and the
/// `__mutsu_*__` markers used by the existing mixin machinery. `attributes` is
/// a separate, private cell for attributes declared by roles in this
/// composition. Keeping the cell behind the same GC node preserves the
/// NaN-box payload shape while making aliases of one mixin share role state.
///
/// The two fields deliberately do not implement `Deref` to one another. A
/// caller must choose whether it is inspecting composition metadata or live
/// role state. `Clone` is the composition-copy operation: it copies the marker
/// map and deep-copies the role cell. Ordinary `Value` cloning only clones the
/// containing `Gc<MixinOverrides>`, and therefore aliases both fields.
///
/// `type_name` is what `.^set_name` gave this composition (ADR-0060). It is
/// written through every alias, and the composition-keyed node it lives on is
/// shared by every thread spawned after the node was made, so it sits behind
/// its own lock rather than in `overrides`, which readers walk unlocked
/// (#14765). See `mixin_type_name.rs`.
#[derive(Debug)]
pub struct MixinOverrides {
    overrides: ValueMap,
    attributes: Gc<InstanceAttrs>,
    type_name: RwLock<Option<Arc<str>>>,
    /// The methods `.^add_method` installed on this composition (see
    /// `mixin_added_methods.rs`).
    added_methods: RwLock<mixin_added_methods::AddedMethods>,
    /// The memoized `+{...}` suffix of this composition's type name for one
    /// base name (see `mixin_type_name.rs`); cleared by every `&mut self`
    /// accessor of `overrides`.
    name_suffix: NameSuffixMemo,
}

impl MixinOverrides {
    pub fn new(overrides: ValueMap) -> Self {
        let state = Self::with_attributes(overrides, AttrMap::new());
        state.seed_missing_attributes();
        state
    }

    pub fn with_attributes(overrides: ValueMap, attributes: AttrMap) -> Self {
        Self {
            overrides,
            attributes: Gc::new(InstanceAttrs::role_storage(attributes)),
            type_name: RwLock::new(None),
            added_methods: RwLock::default(),
            name_suffix: NameSuffixMemo::default(),
        }
    }

    /// The composition/override map. This is the only map used for type
    /// identity, method overrides, and marker inspection.
    pub fn overrides(&self) -> &ValueMap {
        &self.overrides
    }

    pub fn overrides_mut(&mut self) -> &mut ValueMap {
        self.name_suffix.forget();
        &mut self.overrides
    }

    pub fn attributes(&self) -> &Gc<InstanceAttrs> {
        &self.attributes
    }

    /// This composition, keeping `earlier`'s live role cell: what a later
    /// `does` on the same routine composes to (ADR-11827). The object is the
    /// same, so the attribute values an earlier composition's methods wrote
    /// stay visible through it; attributes only this composition declares are
    /// seeded from its own cell.
    // Cost: O(m + a), m = marker entries, a = role attributes.
    pub fn rebased_on(&self, earlier: &MixinOverrides) -> Self {
        for (key, value) in self.attributes.to_map().iter() {
            earlier.attributes.insert_if_absent(*key, value.clone());
        }
        Self {
            overrides: self.overrides.clone(),
            attributes: earlier.attributes.clone(),
            type_name: RwLock::new(self.type_name()),
            added_methods: RwLock::new(self.added_methods_snapshot()),
            name_suffix: NameSuffixMemo::default(),
        }
    }

    /// Seed newly composed role attributes into the live role cell without
    /// overwriting a value that an earlier method call already established.
    pub fn seed_missing_attributes(&self) {
        let role_names: Vec<String> = self
            .overrides
            .keys()
            .filter_map(|key| key.strip_prefix("__mutsu_role__"))
            .map(str::to_string)
            .collect();
        for (key, value) in &self.overrides {
            let Some(name) = key.strip_prefix("__mutsu_attr__") else {
                continue;
            };
            if role_names.is_empty() {
                // Compatibility for ad-hoc/legacy values that have an
                // attribute marker but no role declaration marker.
                self.attributes
                    .insert_if_absent(Symbol::intern(name), value.clone());
            } else {
                for role_name in &role_names {
                    self.attributes
                        .insert_if_absent(self.role_attribute_key(role_name, name), value.clone());
                }
            }
        }
    }

    pub fn role_attribute(&self, owner: &str, name: &str) -> Option<Value> {
        let key = self.role_attribute_key(owner, name);
        let map = self.attributes.as_map();
        map.get(key)
            .or_else(|| map.get(Symbol::intern(name)))
            .cloned()
    }

    pub fn set_role_attribute_by_name(&self, name: &str, value: Value) -> bool {
        let keys: Vec<Symbol> = self
            .attributes
            .as_map()
            .keys()
            .copied()
            .filter(|key| key.as_str() == name || key.as_str().ends_with(&format!("\0{name}")))
            .collect();
        if keys.is_empty() {
            return false;
        }
        for key in keys {
            self.attributes.store_through_container(key, value.clone());
        }
        true
    }

    /// A copy that keeps the attribute cell: both read and write the same
    /// role attributes.
    // Cost: O(m), m = marker entries.
    pub fn clone_sharing_attributes(&self) -> Self {
        Self {
            overrides: self.overrides.clone(),
            attributes: self.attributes.clone(),
            type_name: RwLock::new(self.type_name()),
            added_methods: RwLock::new(self.added_methods_snapshot()),
            name_suffix: NameSuffixMemo::default(),
        }
    }

    /// Update one role's live attribute, preferring its owner-qualified cell
    /// entry and falling back to the legacy bare entry for pre-cell values.
    pub fn set_role_attribute(&self, owner: &str, name: &str, value: Value) -> bool {
        let key = {
            let map = self.attributes.as_map();
            let qualified = self.role_attribute_key(owner, name);
            if map.contains_key(qualified) {
                Some(qualified)
            } else {
                let bare = Symbol::intern(name);
                map.contains_key(bare).then_some(bare)
            }
        };
        if let Some(key) = key {
            self.attributes.store_through_container(key, value);
            true
        } else {
            false
        }
    }

    pub fn role_attribute_by_name(&self, name: &str) -> Option<Value> {
        let suffix = format!("\0{name}");
        self.attributes
            .as_map()
            .iter()
            .find(|(key, _)| key.as_str() == name || key.as_str().ends_with(&suffix))
            .map(|(_, value)| value.clone())
    }

    // Map-shaped accessors keep the representation migration local while
    // callers are moved to the explicit `overrides()` API. They are not a
    // Deref implementation: taking a clone of this state always has the
    // intentionally different deep-copy semantics documented above.
    pub fn get<Q>(&self, key: &Q) -> Option<&Value>
    where
        String: std::borrow::Borrow<Q>,
        Q: std::hash::Hash + Eq + ?Sized,
    {
        self.overrides.get(key)
    }

    pub fn get_mut<Q>(&mut self, key: &Q) -> Option<&mut Value>
    where
        String: std::borrow::Borrow<Q>,
        Q: std::hash::Hash + Eq + ?Sized,
    {
        self.name_suffix.forget();
        self.overrides.get_mut(key)
    }

    pub fn contains_key<Q>(&self, key: &Q) -> bool
    where
        String: std::borrow::Borrow<Q>,
        Q: std::hash::Hash + Eq + ?Sized,
    {
        self.overrides.contains_key(key)
    }

    pub fn insert(&mut self, key: String, value: Value) -> Option<Value> {
        self.name_suffix.forget();
        self.overrides.insert(key, value)
    }

    pub fn entry(&mut self, key: String) -> std::collections::hash_map::Entry<'_, String, Value> {
        self.name_suffix.forget();
        self.overrides.entry(key)
    }

    pub fn iter(&self) -> std::collections::hash_map::Iter<'_, String, Value> {
        self.overrides.iter()
    }

    pub fn iter_mut(&mut self) -> std::collections::hash_map::IterMut<'_, String, Value> {
        self.name_suffix.forget();
        self.overrides.iter_mut()
    }

    pub fn keys(&self) -> std::collections::hash_map::Keys<'_, String, Value> {
        self.overrides.keys()
    }

    pub fn values(&self) -> std::collections::hash_map::Values<'_, String, Value> {
        self.overrides.values()
    }

    pub fn len(&self) -> usize {
        self.overrides.len()
    }

    pub fn is_empty(&self) -> bool {
        self.overrides.is_empty()
    }

    pub fn remove<Q>(&mut self, key: &Q) -> Option<Value>
    where
        String: std::borrow::Borrow<Q>,
        Q: std::hash::Hash + Eq + ?Sized,
    {
        self.name_suffix.forget();
        self.overrides.remove(key)
    }
}

impl From<ValueMap> for MixinOverrides {
    fn from(overrides: ValueMap) -> Self {
        Self::new(overrides)
    }
}

impl Clone for MixinOverrides {
    /// A new attribute cell with its own scalar slots, holding the same
    /// arrays, hashes and objects: `.clone` copies an object shallowly, and
    /// the copies the runtime makes while it composes a mixin must not detach
    /// an attribute from the array or hash it was given (#23067). That is why
    /// this does not go through `InstanceAttrs::clone`, a snapshot that
    /// detaches them.
    // Cost: O(m + a), m = marker entries, a = attribute slots.
    fn clone(&self) -> Self {
        let mut attributes = self.attributes.to_map();
        for value in attributes.values_mut() {
            let inner = match value.view() {
                ValueView::ContainerRef(cell) => cell.load(),
                _ => continue,
            };
            *value = inner;
        }
        Self {
            overrides: self.overrides.clone(),
            attributes: Gc::new(InstanceAttrs::role_storage(attributes)),
            type_name: RwLock::new(self.type_name()),
            added_methods: RwLock::new(self.added_methods_snapshot()),
            name_suffix: NameSuffixMemo::default(),
        }
    }
}

impl MixinOverrides {
    /// The representation-level copy `nqp::clone` makes: a new attribute cell
    /// whose slots hold the same values (containers included) as this one, so
    /// a later bind on either side is its own while an assignment through a
    /// shared container shows in both, as MoarVM's shallow object copy does.
    // Cost: O(a), a = attribute slots.
    pub fn repr_clone(&self) -> Self {
        Self {
            overrides: self.overrides.clone(),
            attributes: Gc::new((*self.attributes).clone()),
            type_name: RwLock::new(self.type_name()),
            added_methods: RwLock::new(self.added_methods_snapshot()),
            name_suffix: NameSuffixMemo::default(),
        }
    }
}

impl PartialEq for MixinOverrides {
    fn eq(&self, other: &Self) -> bool {
        // Mutable role state is not composition metadata. Equality and type
        // identity retain their pre-cell semantics. The `.^set_name` name was
        // an `overrides` entry before it got its own lock, and still counts.
        self.overrides == other.overrides && self.type_name() == other.type_name()
    }
}

/// How the bytes of one element read back out of a [`BufData`] node.
///
/// The node stores bytes; this is what says whether those bytes spell an
/// unsigned integer, a two's-complement signed one, or an IEEE float. It
/// started as a single `signed: bool` — enough for `Buf`/`Blob`, whose element
/// types are all integers — and became an enum for ADR-0015 P3, because a
/// `CArray[num64]` shares this node and its elements are `Num`s.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub enum ElemKind {
    /// `uint8` … `uint64`, and every plain `Buf`/`Blob`/`utf8`/`utf16`.
    Uint,
    /// `int8` … `int64`: sign-extended from the element's own width on the way
    /// out.
    Int,
    /// `num32` / `num64`: the bytes are an IEEE-754 float of the element width.
    Float,
}

impl ElemKind {
    /// Whether an element reads back sign-extended.
    pub fn is_signed(self) -> bool {
        matches!(self, ElemKind::Int)
    }
}

/// The element storage of a `Buf`/`Blob`, as contiguous native bytes
/// (ADR-0015 P2), and of a native-backed `CArray[T]` (P3).
///
/// This is a **payload-only** GC node: it holds no `Value`s, so it cannot take
/// part in a cycle, `Trace` is an empty body, and ADR-0001's container type
/// filter keeps paying nothing for it. It replaces the `Array` of one boxed
/// `Value::Int` per element that a `Buf` used to carry — a megabyte buffer cost
/// a million boxed `Value`s and a million GC edges to trace; it now costs a
/// megabyte and no edges.
///
/// The element **type** used to live only in the class-name string
/// (`Buf[uint16]`), which is why mutsu could not tell `Blob[int8]` from
/// `Blob[uint8]` on the way back out. It is data now: `width` bytes per
/// element, `signed` deciding how those bytes read back.
///
/// Bytes are stored little-endian, matching every `.read-*`/`.write-*` default
/// and what `.decode` on a `buf16` already produced.
#[derive(Debug, Clone, PartialEq)]
pub struct BufData {
    /// `elems * width` bytes. This is the buffer C is handed a pointer into, so
    /// it is contiguous and never a `Vec<Value>` again. A [`BufBytes`] rather
    /// than a `Vec<u8>` so that removing or inserting at the front is O(1)
    /// amortized, as in MoarVM's `VMArray` (#9191).
    pub bytes: BufBytes,
    /// Bytes per element: 1, 2, 4 or 8.
    pub width: u8,
    /// How those bytes read back — see [`ElemKind`].
    pub kind: ElemKind,
    /// The synthesised REPR body, allocated on first `.WHERE` and owned by this
    /// node — see [`value_buf_repr::ReprBody`]. Which layout it holds is decided
    /// by the *container* asking (`MVMArrayB` for a `Buf`, `CArrayB` for a
    /// `CArray`), not by the node.
    pub body: value_buf_repr::ReprBody,
}

impl BufData {
    /// A buffer node over `bytes`, with no REPR body yet: the body block is
    /// allocated the first time something asks for the buffer's `.WHERE`.
    pub fn new(bytes: Vec<u8>, width: u8, kind: ElemKind) -> BufData {
        BufData {
            bytes: BufBytes::from(bytes),
            width,
            kind,
            body: value_buf_repr::ReprBody::default(),
        }
    }

    /// The number of elements the node holds.
    pub fn elems(&self) -> usize {
        self.bytes.len() / (self.width.max(1) as usize)
    }
}

/// Bag data: wraps HashMap<String, NumBigInt> with optional original-typed keys.
/// Implements Deref to HashMap<String, NumBigInt> so existing code works unchanged.
/// Weights are arbitrary-precision so a BagHash weight can exceed i64::MAX.
#[derive(Debug, Clone)]
pub struct BagData {
    pub counts: HashMap<String, NumBigInt>,
    /// Maps string keys back to original Values (e.g. Int(2), Bool(false)).
    /// Only populated when the Bag is created from mixed-type data.
    pub original_keys: Option<ValueMap>,
    /// Element value-type constraint (e.g. `Int` for `BagHash[Int]`), if any.
    pub value_type: Option<String>,
    /// Key-type constraint for parameterized QuantHashes, if any.
    pub key_type: Option<String>,
    /// Declared container type name (e.g. `BagHash`, `Bag[Int]`), if any.
    /// Embedded here (not in a pointer-keyed side table) so it travels with
    /// the container through copy-on-write and can never be inherited by an
    /// unrelated container via Arc-pointer reuse.
    pub declared_type: Option<String>,
    /// The identity a mutable one (`SetHash`, `BagHash`, `MixHash`) reports
    /// as its `.WHICH`; a store keeps it, a copy gets its own.
    pub which_id: which_id::WhichId,
}

/// Set data: wraps `HashSet<String>` with optional original-typed keys.
/// Implements `Deref` to `HashSet<String>` so existing code works unchanged.
#[derive(Debug, Clone)]
pub struct SetData {
    pub elements: HashSet<String>,
    /// Maps string keys back to original Values (e.g. Int(2), Bool(false)).
    /// Only populated when the Set is created from mixed-type data.
    pub original_keys: Option<ValueMap>,
    /// Element value-type constraint (e.g. `Str` for `SetHash[Str]`), if any.
    pub value_type: Option<String>,
    /// Key-type constraint for parameterized QuantHashes, if any.
    pub key_type: Option<String>,
    /// Declared container type name (e.g. `SetHash`, `Set[Int]`), if any.
    /// Embedded here (not in a pointer-keyed side table) so it travels with
    /// the container through copy-on-write and can never be inherited by an
    /// unrelated container via Arc-pointer reuse.
    pub declared_type: Option<String>,
    /// The identity a mutable one (`SetHash`, `BagHash`, `MixHash`) reports
    /// as its `.WHICH`; a store keeps it, a copy gets its own.
    pub which_id: which_id::WhichId,
}

/// Mix data: wraps HashMap<String, f64> with optional original-typed keys.
/// Implements Deref to HashMap<String, f64> so existing code works unchanged.
#[derive(Debug, Clone)]
pub struct MixData {
    pub weights: HashMap<String, MixWeight>,
    /// Maps string keys back to original Values (e.g. Int(2), Bool(false)).
    /// Only populated when the Mix is created from mixed-type data.
    pub original_keys: Option<ValueMap>,
    /// Element value-type constraint (e.g. `Real` for `MixHash`), if any.
    pub value_type: Option<String>,
    /// Key-type constraint for parameterized QuantHashes, if any.
    pub key_type: Option<String>,
    /// Declared container type name (e.g. `MixHash`, `Mix[Int]`), if any.
    /// Embedded here (not in a pointer-keyed side table) so it travels with
    /// the container through copy-on-write and can never be inherited by an
    /// unrelated container via Arc-pointer reuse.
    pub declared_type: Option<String>,
    /// The identity a mutable one (`SetHash`, `BagHash`, `MixHash`) reports
    /// as its `.WHICH`; a store keeps it, a copy gets its own.
    pub which_id: which_id::WhichId,
}

mod aliased_mut;
pub mod big_gcd;
pub mod big_rat_ops;
mod gather_origin;
pub(crate) mod instance_recycle;
pub use gather_origin::GatherOrigin;
pub mod ancestor_stack;
pub mod array_coerce;
mod array_data_ops;
mod array_elem_assign;
mod array_holes;
mod array_nil_store;
pub use array_nil_store::{NativeNilStore, NativeNilStoreOp, native_store_refuses};
mod array_plain_read;
mod array_raw_writes;
pub mod array_shared_store;
/// The instance-attribute map (`Symbol -> Value`); see [`AttrMap`].
mod attr_detach;
mod attr_extra;
mod attr_map;
mod attr_site;
mod attr_slots;
mod attr_store_kind;
mod bareword_site;
pub mod buf_class_names;
pub mod call_args;
pub mod capture_text;
pub mod cell_bound;
pub mod cell_descriptor_hook;
pub mod cell_edit;
mod cell_meta;
pub use cell_edit::PlaceMut;
pub mod cell_publish;
pub mod cell_snapshot;
pub mod cell_snapshot_stats;
pub mod compare;
pub mod container_lane;
pub mod container_lock;
pub mod container_read;
mod dispatch_shape;
mod hash_plain_read;
pub mod mixin_identity;
pub mod snapshot_version;
pub use dispatch_shape::iterator_kind::native_iterator_is_lazy;
mod pair_value_swap;
pub mod quanthash_render;
mod rakuast_fill;
pub mod render_guard;
pub mod seq_gen;
mod varref_declared;
pub use dispatch_shape::iterator_kind::{
    MAP_GREP_STREAM_ATTR, MONOTONIC_ITERATOR_ATTR, NONDETERMINISTIC_ITERATOR_ATTR,
    NOT_PREDICTIVE_ITERATOR_ATTR, native_iterator_determinism, shape_of as iterator_shape_of,
};
pub use dispatch_shape::{
    ANY_LIST_FOR_CLOSED_SHAPES, COOL_TEXT_FOR_CLOSED_SHAPES, DispatchShape, MU_FOR_CLOSED_SHAPES,
    ROLES_WITH_ROWS, const_str_eq, cool_numeric_method,
};
pub use varref_declared::VarRefDeclared;
mod compile_error_value;
mod display;
/// Deferred vivification path steps ([`EntryStep`] / [`EntryTerminal`]).
mod entry_path;
mod enum_display;
mod error;
mod error_construct;
mod error_typed;
mod host_value_ext;
pub mod missing_param;
mod short_type_name;
pub mod value_arg_role_display;
pub use host_value_ext::install_codec as install_host_value_codec;
pub use host_value_ext::{install_host_factory, make_scalar_cell};
mod ast_host_state;
pub use ast_host_state::{
    FunctionDefHostExt, ParamDefHostExt, captured_readonly_slot, dispatchee_slot, routine_cell_slot,
};
mod ast_constant;
mod literal_value;
mod slang_lang_value;
pub use slang_lang_value::decode_slang_activations;
mod regex_lit_value;
/// The runtime side of the syntax types (ADR-21905 slice 8): extension traits,
/// since the syntax crate cannot carry inherent methods that name `Value`.
pub use ast_constant::{ExprConstantExt, StmtConstantExt};
pub use host_value_ext::HostValueExt;
pub use literal_value::LiteralValueExt;
pub use rakuast_item_value::ItemValueExt;
pub use regex_lit_value::RegexLitValueExt;
pub use slang_lang_value::SlangUseArgExt;
mod type_rename_display;
pub use error_typed::is_nominal_type_object_of;
pub mod exception_message;
mod exception_message_core;
mod exception_message_syntax;
pub mod flat;
pub mod frame_fixtures;
pub mod gist;
mod guards;
/// The hash key type ([`HashKey`]): inline for short keys, `Arc<str>` beyond.
pub mod hash_key;
pub mod hyper_config;
pub mod identity;
/// `Hash for Value`: the declaration-identity hash the AST fingerprints use.
mod identity_hash;
pub mod identity_index;
pub mod label;
pub mod lazy_attrs;
mod lex_import_site;
mod method_site;
pub mod orphan_destroys;
mod rakuast_attr;
mod regex_source;
mod sub_decl_index;
mod type_decl_site;
pub mod user_key_map;
pub use hash_key::HashKey;
pub use user_key_map::ValueMap;
/// ADR-0016 P5 seam: `Match`-representation accessor helpers.
pub mod match_helpers;
mod match_lazy;
mod match_lazy_seams;
pub mod match_view;
pub mod node_composition;
pub mod which_id;
pub use match_lazy::{ActionWalkNode, MatchNode};
mod mix_weight;
mod mixin_added_methods;
mod mixin_role_attr_key;
mod mixin_type_name;
use mixin_type_name::NameSuffixMemo;
/// NaN-boxed 8-byte representation core (3b-1 step B): the packed word that
/// IS the `Value` storage. The only module that knows the bit layout.
mod nanbox;
mod typed_peek;
pub use mix_weight::MixWeight;
pub use mix_weight::mix_weight_render;
pub use mix_weight::mix_weight_to_value;
pub use typed_peek::InstancePeek;
pub mod numeric_coerce;
pub mod numeric_payload;
mod param_copy;
pub mod routine_cell;
pub mod routine_context_handle;
pub mod routine_prototype;
pub use routine_cell::{DeclaredTraits, RoutineCell};
pub use routine_context_handle::RoutineContextHandle;
pub use routine_prototype::RoutinePrototype;
mod quanthash_store;
pub mod raku_repr;
mod rakuast_arg_list;
mod rakuast_colonpair;
mod rakuast_edit;
pub mod rakuast_item_value;
pub use rakuast_item_value::node_accessor_value;
mod rakuast_replace_body;
pub mod shaped_array;
pub mod shaped_hash;
pub use nanbox::CONTAINER_CELLS;
pub use nanbox::ElementStoreShape;
#[cfg(feature = "jit")]
pub use nanbox::jit_words;
pub mod buf_bytes;
pub mod eqv_container_type;
mod native_backing;
mod uni_codes;
pub use uni_codes::UniCodes;
mod promise_await;
pub mod promise_wake;
pub mod quanthash_keys;
pub mod quanthash_weights;
pub mod radix_numeric;
pub mod rat_parts;
pub mod regex_caps;
pub mod seq_body;
mod serde_support;
pub use serde_support::PortableValue;
pub mod attribute_class;
pub mod failure_class;
mod inline_given;
pub mod param_trait_meta;
mod parked_frame;
pub mod proc_status;
mod range_written;
pub mod sig_elem_flags;
pub mod signature;
mod signature_eqv;
pub use signature_eqv::same_destructuring;
mod signature_param_raku;
mod signature_render;
mod signature_smartmatch;
pub mod signature_where;
pub mod split_lines;
pub mod state_scope_reaper;
mod str_body;
pub mod str_increment;
pub mod str_iter;
pub mod str_numeric;
pub mod string_range;
pub mod supply_class;
mod sync_cell;
pub mod temporal_core;
pub mod temporal_second;
pub mod to_list;
mod to_list_range;
pub mod type_name;
pub mod types;
pub mod types_eqv;
pub mod types_isa;
pub mod types_truthy;
pub use inline_given::{InlineGivenScope, TopicElement, TopicSource};
pub use parked_frame::{
    FrameKey, HiddenDynamic, LetSaveEntry, ParkedFrame, SlotVerdicts, SuspendedLoopScope,
    SuspendedRegistry,
};
mod value_async;
pub use value_async::{UnhandledBreak, unhandled_promise_text};
mod value_channel_taps;
pub use buf_bytes::BufBytes;
pub use value_channel_taps::{ChannelEnd, TapPoll};
pub mod value_buf;
pub mod value_buf_repr;
pub mod value_carray;
mod value_collections;
mod value_enum;
mod value_eq;
mod value_gc;
mod value_instance;
mod value_lazy;
mod value_lazy_ctors;
pub mod version_cmp;
mod vm_collection;
pub use str_iter::{
    StrIterMode, StrIterSpec, parse_limit as str_iter_limit, str_iter_count, str_iter_seq,
};
pub use vm_collection::BOOT_SCALAR_VALUE_ATTR;
pub mod list_gen;
pub mod list_gen_mappy;
pub mod list_gen_rotor;
mod map_grep_items;
pub use map_grep_items::{MapGrepChain, MapGrepItems};
mod pure_cursor;
pub use list_gen::{ListGen, PositionalMode};
pub use pure_cursor::PureCursor;
mod container_ref_flavor;
mod element_share_holder;
use container_ref_flavor::ContainerRefFlavor;
mod hash_slot;
mod value_methods_a;
mod value_methods_b;
mod value_methods_c;
pub use value_methods_c::ParseResultExtras;
mod value_setbagmix;
mod value_str_append;
mod value_str_append_nfc;
pub use str_body::InlineStr;
pub use str_body::STRAND_MIN_BYTES;
pub use str_body::StrBody;
#[cfg(feature = "jit")]
pub use value_str_append_nfc::append_direct;
pub use value_str_append_nfc::{StrAppendPlan, has_nfc_boundary_before};
pub mod sha1;
mod slip_items;
mod view;
pub mod waker;
pub mod which_key;

mod native_cache_shapes;
mod seq_body_shapes;

pub use crate::gc::gc_contents_mut;
pub use aliased_mut::gc_data_mut;
pub use attr_map::{
    AttrBits, AttrKey, AttrMap, ClassLayout, OBJAT_STR_PAYLOAD, OBJAT_SUBCLASS_MARKER,
    attr_twigil_base, attr_twigil_sigil, is_attr_twigil_sym,
};
pub use attr_site::AttrSiteCaches;
pub use attr_store_kind::AttrStoreKind;
pub use bareword_site::{BarewordSiteCaches, SiteContext};
pub use entry_path::EntryRoot;
pub use entry_path::EntryStep;
pub use entry_path::EntryTerminal;
pub use entry_path::is_container_hole;
pub use guards::{ArcRef, GcRef, RefGuard, WeakGcRef};
pub use lex_import_site::LexImportSiteCaches;
pub use method_site::MethodSiteCaches;
pub(in crate::value) use nanbox::NanBox;
use native_backing::NativeBacking;
pub use seq_body::live_lists;
pub use seq_body::{
    HyperCall, HyperRead, HyperStage, MapGrepMode, PrefixSource, PullOut, SeqBody, SeqSource,
    SeqTaken, SeqView, is_regex_comb_iterator,
};
pub use sub_decl_index::SubDeclNameIndex;
pub use type_decl_site::TypeDeclSiteCaches;

/// A `'static` Nil for call sites that keep a `&Value` beyond one expression:
/// `&Value::NIL` stopped const-promoting once `Value` gained `Drop` (the
/// NaN-box word releases its payload). Nil owns no payload, so a static is
/// free.
pub static NIL_VALUE: Value = Value(NanBox::NIL);
pub use routine_cell::peel_mixins;
pub use slip_items::{SlipItems, SlipNode};
pub use types::{
    constraint_without_named_args, parametric_role_display_name, parametric_role_name,
    positional_role_args, role_mixin_suffix, what_type_name,
};
pub use view::ValueView;

/// Get current time as seconds since UNIX epoch. On WASM the host's
/// `Date.now()` supplies it, plus whatever the cooperative scheduler's virtual
/// clock has been advanced by (see `wasm_sched`), so a `sleep` is
/// visible to `now` / `time` / `DateTime.now` exactly as it is natively.
pub fn current_time_secs_f64() -> f64 {
    #[cfg(not(target_arch = "wasm32"))]
    {
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map(|d| d.as_secs_f64())
            .unwrap_or(0.0)
    }
    #[cfg(target_arch = "wasm32")]
    {
        crate::thread_compat::js_epoch_secs() + crate::wasm_sched::clock_offset_secs()
    }
}

pub use display::is_core_metamodel_name;
pub use display::with_quanthash_render_guard;
pub use display::{format_complex, format_num, wordcase_segments, wordcase_with};
pub use display::{is_internal_anon_type_name, is_nameless_anon_type_name};
pub use display::{my_package_stub_name, user_facing_type_name};
pub use enum_display::{
    ENUM_ROLE_SITE, enum_display_name, enum_which_name, is_package_enum_declared_name,
    note_enum_display_name, type_arg_display_name, unique_enum_key_for_declared_name,
};
pub use error::LazyBacktraceText;
pub use error::expected_type_object;
pub use error::{
    CatchInlinePayload, CatchInlineVerdict, Control, ReturnOrigin, RuntimeError, RuntimeErrorCode,
};
pub use short_type_name::short_type_name;
pub use type_rename_display::{note_type_rename, type_rename_display};
// SubData is re-exported so callers can destructure Value::Sub(data)

static INSTANCE_ID_COUNTER: AtomicU64 = AtomicU64::new(1);

/// The instance id reserved for the `IterationEnd` sentinel
/// ([`Value::iteration_end`]); [`next_instance_id`] counts up from 1 and never
/// reaches it.
pub const ITERATION_END_ID: u64 = u64::MAX;

#[derive(Debug, Clone)]
pub struct PendingInstanceDestroy {
    pub class_name: Symbol,
    pub attributes: AttrMap,
    /// The dying object's identity, so every DESTROY in the MRO sees the same `self`.
    pub id: u64,
}

thread_local! {
    static PENDING_INSTANCE_DESTROYS: RefCell<Vec<PendingInstanceDestroy>> = const { RefCell::new(Vec::new()) };
    /// When true, suppress queuing new DESTROY items (we are already inside a DESTROY handler).
    static IN_DESTROY_HANDLER: RefCell<bool> = const { RefCell::new(false) };
}

/// Whether the program has EVER registered a user `DESTROY` submethod (on a
/// class or in a role). Monotonic and process-global: registration only ever
/// adds one, so a `false` reading means no `DESTROY` exists anywhere, and the
/// whole queue-and-walk dance around instance death is provably a no-op.
///
/// Without this every user instance death cloned its entire attribute map into
/// a pending queue, and `run_pending_instance_destroys` then walked the MRO
/// looking for a `DESTROY` that cannot exist -- two `Symbol::intern`s per MRO
/// level, per dead instance. On `bench-ctor` (a 21-attribute class) that was
/// ~8 interns plus a 21-entry map clone per construction, all discarded.
/// Read at CONSTRUCTION (`InstanceAttrs::new`), as rakudo decides: a `DESTROY`
/// added later (an `.^add_method`, an `EVAL`ed class) fires for the instances
/// built after it is registered, not for those already alive. The death-side
/// reads below stay as a cheap guard.
static ANY_DESTROY_DECLARED: AtomicBool = AtomicBool::new(false);

/// Record that a user `DESTROY` submethod now exists (see
/// [`ANY_DESTROY_DECLARED`]). Idempotent; never cleared.
pub fn note_destroy_method_declared() {
    ANY_DESTROY_DECLARED.store(true, Ordering::Release);
}

/// Whether any user `DESTROY` submethod has been registered.
#[inline]
pub fn any_destroy_method_declared() -> bool {
    ANY_DESTROY_DECLARED.load(Ordering::Acquire)
}

/// Set the in-destroy-handler flag to suppress recursive DESTROY queuing.
pub fn set_in_destroy_handler(value: bool) {
    IN_DESTROY_HANDLER.with(|flag| *flag.borrow_mut() = value);
}

fn is_in_destroy_handler() -> bool {
    IN_DESTROY_HANDLER.with(|flag| *flag.borrow())
}

/// DESTROY-dedup table (ADR-19510 D4): for an id that more than one node may
/// carry, how many *registered* nodes of it are alive, and whether the fresh
/// node of it (the one built when the id was minted) may still be alive.
///
/// Two nodes carry one id only when a legacy rebuild calls
/// `make_instance_with_id` with the id of an existing object. Such a node
/// registers ([`register_shared_id`]); a node built with an id minted for it
/// (`InstanceAttrs::new_fresh`) does not, and an alias node
/// (`InstanceAttrs::with_class`) never queues a DESTROY at all. The DESTROY of
/// an id fires once, at the death of its last node.
///
/// SHARDED by id so the bookkeeping never funnels every thread through one
/// global mutex (under GC=on the dead sweep drops candidates in 16k-node
/// batches while worker threads keep constructing — one global lock measured
/// 3.5-4.2s of ping-pong per collect on S17-lowlevel/thread.t).
const LIVE_REFCOUNT_SHARDS: usize = 64;

#[derive(Debug)]
struct SharedIdEntry {
    /// Registered nodes of this id still alive.
    registered: usize,
    /// Whether the id's fresh node may still be alive. The first registration
    /// of a rebuild assumes it is (a rebuild copies a live object, and with no
    /// entry yet that object is the fresh node); its death clears this.
    fresh_alive: bool,
}

/// Number of entries across every shard of the table, so the death of a fresh
/// node in a program with no shared ids costs one load instead of a lock.
static SHARED_ID_ENTRIES: AtomicUsize = AtomicUsize::new(0);

// Keyed by an instance id, which is not attacker-chosen, so the default
// SipHash buys nothing (#9291).
fn live_instance_refcounts(id: u64) -> &'static Mutex<rustc_hash::FxHashMap<u64, SharedIdEntry>> {
    static SHARDS: OnceLock<Vec<Mutex<rustc_hash::FxHashMap<u64, SharedIdEntry>>>> =
        OnceLock::new();
    let shards = SHARDS.get_or_init(|| {
        (0..LIVE_REFCOUNT_SHARDS)
            .map(|_| Mutex::new(rustc_hash::FxHashMap::default()))
            .collect()
    });
    &shards[(id as usize) & (LIVE_REFCOUNT_SHARDS - 1)]
}

/// Count a node built with a caller-supplied `id` (see
/// [`live_instance_refcounts`]). `rebuild`: the node copies a live object of
/// that id, so when the id has no entry yet, the live object is its fresh
/// node. Otherwise (a stable synthetic id, a deserialized one) no fresh node
/// is assumed. Id 0 is a sentinel no fresh node carries.
// Cost: O(1), one shard lock.
fn register_shared_id(id: u64, rebuild: bool) {
    let mut counts = live_instance_refcounts(id)
        .lock()
        .unwrap_or_else(|e| e.into_inner());
    let entry = counts.entry(id).or_insert_with(|| {
        SHARED_ID_ENTRIES.fetch_add(1, Ordering::Relaxed);
        SharedIdEntry {
            registered: 0,
            fresh_alive: rebuild && id != 0,
        }
    });
    entry.registered += 1;
}

/// The bookkeeping of a dying `queue_destroy` node of `id`: whether its
/// death is the death of the object's last node, so its DESTROY is due.
// Cost: O(1): a load for a fresh node while no id is shared, else one shard
// lock.
fn node_death_queues_destroy(id: u64, registered: bool) -> bool {
    if !registered && SHARED_ID_ENTRIES.load(Ordering::Relaxed) == 0 {
        return true;
    }
    let Ok(mut counts) = live_instance_refcounts(id).lock() else {
        return true;
    };
    let Some(entry) = counts.get_mut(&id) else {
        return true;
    };
    if !registered {
        // The fresh node dies while a rebuilt node of it lives: the last of
        // those fires the DESTROY.
        entry.fresh_alive = false;
        return false;
    }
    entry.registered -= 1;
    if entry.registered > 0 {
        return false;
    }
    let fire = !entry.fresh_alive;
    counts.remove(&id);
    SHARED_ID_ENTRIES.fetch_sub(1, Ordering::Relaxed);
    fire
}

/// The mutable attribute cell of an object (Phase 3, Stage 1), held inline in
/// its node (ADR-19510).
pub type AttrCell = RwLock<AttrMap>;

thread_local! {
    /// Addresses of attribute cells this thread is currently holding a read
    /// guard on (with nesting; the same cell can be read-locked recursively).
    /// The writeback consults this to tell apart a *same-thread* read-then-write
    /// (which would self-deadlock on the non-reentrant `RwLock`) from legitimate
    /// *cross-thread* contention (which must block and write — e.g. concurrent
    /// `cas` on a shared instance attribute). See [`write_cell_respecting_reads`].
    static HELD_READ_CELLS: RefCell<Vec<usize>> = const { RefCell::new(Vec::new()) };

    /// Writes to instance cells that were deferred because this thread held a
    /// read guard on the cell at write time (a self-deadlock hazard). Applied —
    /// in order — when the last read guard on that cell is dropped. This keeps a
    /// legacy write-back that runs inside an outstanding `as_map()` borrow (e.g.
    /// the `$obj.attr = v` accessor, whose let-chain condition holds the guard
    /// across the write-back) from either deadlocking *or* silently dropping a
    /// real mutation.
    static PENDING_CELL_WRITES: RefCell<Vec<PendingCellWrite>> = const { RefCell::new(Vec::new()) };
}

/// A deferred cell write: `(cell address, what to write)`. See
/// [`PENDING_CELL_WRITES`]. The address is enough: a write is only deferred
/// while this thread holds a read guard on the cell, so the object outlives
/// the queue entry, and the last such guard applies it through its own
/// reference to the cell.
type PendingCellWrite = (usize, PendingWrite);

/// What a deferred cell write does once it can take the write lock.
#[derive(Debug)]
pub enum PendingWrite {
    /// Replace the whole map ([`InstanceAttrs::commit_attrs`]).
    Replace(AttrMap),
    /// Apply a per-key delta ([`InstanceAttrs::commit_attrs_delta`]): `Some(v)`
    /// stores, `None` removes. Keys absent from the list keep whatever the cell
    /// holds — which is the whole point, since another thread may have written
    /// them while this write was queued.
    Delta(Vec<(Symbol, Option<Value>)>),
}

impl PendingWrite {
    /// Apply to an already-locked map.
    fn apply(self, map: &mut AttrMap) {
        match self {
            PendingWrite::Replace(new) => *map = new,
            PendingWrite::Delta(ops) => {
                for (key, op) in ops {
                    match op {
                        Some(value) => {
                            map.insert(key, value);
                        }
                        None => {
                            map.remove(key);
                        }
                    }
                }
            }
        }
    }
}

/// How many deferred cell writes exist across all threads. Deferral is a rare
/// self-deadlock escape hatch, but EVERY [`AttrReadGuard`] drop had to consult
/// the (per-thread) queue to find out -- a second thread-local access plus a
/// `RefCell` borrow and a `Vec::retain` per attribute read, ~40 reads per
/// `bench-ctor` construction. A relaxed load of this counter answers "nothing
/// is deferred anywhere" in a couple of instructions. Global rather than
/// per-thread on purpose: over-reporting (another thread has a deferral) only
/// makes this thread run the correct, and empty, scan.
static PENDING_CELL_WRITE_COUNT: AtomicUsize = AtomicUsize::new(0);

/// Whether any deferred cell write may exist; see [`PENDING_CELL_WRITE_COUNT`].
pub(super) fn pending_cell_writes_possible() -> bool {
    PENDING_CELL_WRITE_COUNT.load(Ordering::Relaxed) > 0
}

/// Record that a deferred cell write was queued / drained.
pub(super) fn note_pending_cell_write_pushed() {
    PENDING_CELL_WRITE_COUNT.fetch_add(1, Ordering::Relaxed);
}

pub(super) fn note_pending_cell_writes_drained(n: usize) {
    if n > 0 {
        PENDING_CELL_WRITE_COUNT.fetch_sub(n, Ordering::Relaxed);
    }
}

fn cell_addr(cell: &RwLock<AttrMap>) -> usize {
    cell as *const RwLock<AttrMap> as usize
}

/// A read guard over an instance's attribute map. Derefs to `&AttrMap`, so the
/// vast majority of read sites (`.get`, `.iter`, `.len`, `for (k, v) in ...`)
/// and `&guard` argument coercions to `&AttrMap` keep working unchanged. On
/// construction it records the cell address in [`HELD_READ_CELLS`]; on drop it
/// removes it and, when this was the last read guard on the cell, applies any
/// write that was deferred while the cell was read-locked.
pub struct AttrReadGuard<'a> {
    // `Option` so `Drop` can release the read lock *before* flushing deferred
    // writes — otherwise the flush's blocking write lock would deadlock against
    // this guard's own still-held read lock (struct fields drop after `drop`).
    guard: Option<std::sync::RwLockReadGuard<'a, AttrMap>>,
    /// The cell this guard reads: its address keys [`HELD_READ_CELLS`], and
    /// the drop applies deferred writes through it.
    cell: &'a AttrCell,
}

#[derive(Debug)]
pub struct InstanceAttrs {
    /// The object's type, as an interned `Symbol` id. Interior-mutable so that
    /// `does` can *rebless* the object in place: mixing a role in creates the
    /// `C+{R}` mixin type and retags this very node, so every alias of the
    /// instance — not just the variable `does` was written on — sees the mixin
    /// (Raku's `does` mutates the object; `but` is the copying one).
    class_name: std::sync::atomic::AtomicU32,
    /// Where the attributes live (ADR-19510): inline in this node, or in the
    /// node this one is an alias of.
    ///
    /// Cross-frame *sharing* (the Raku object-identity semantics that makes an
    /// in-place mutation visible to every alias) comes from cloning the
    /// `crate::gc::Gc<InstanceAttrs>` held by `Value::Instance`. A node that
    /// shows the same object under another class tag
    /// ([`InstanceAttrs::with_class`]) is an [`InstanceHome::Alias`] and
    /// forwards every access to its owner. An explicit `InstanceAttrs::clone`
    /// (see the manual `Clone` impl) instead makes an *independent* deep copy
    /// with a fresh cell.
    home: InstanceHome,
    id: u64,
    queue_destroy: bool,
    /// Whether this node is counted in `live_instance_refcounts` (ADR-19510
    /// D4): built with a caller-supplied id that another live node may carry.
    /// A node built with an id minted for it is the only node of that id and
    /// stays out of the table.
    registered: bool,
    /// Whether the side state may still hold a lazy attribute source: the cheap
    /// test every attribute access makes before touching the cell (see
    /// `InstanceAttrs::cell`). Cleared once the source is materialized. Only
    /// meaningful on an owner node.
    lazy_pending: std::sync::atomic::AtomicBool,
    /// Once-guard for DESTROY queueing: `Trace::finalize` (GC-on refcount
    /// death / cycle reclaim) and Rust `Drop` (GC-off, and the eventual memory
    /// drop of a GC node) funnel into the same `finalize_destroy`; whichever
    /// runs first wins and the other becomes a no-op.
    finalized: std::sync::atomic::AtomicBool,
}

/// Where an [`InstanceAttrs`] node keeps its attributes (ADR-19510).
#[derive(Debug)]
pub enum InstanceHome {
    /// The object itself: its lock, its slots and its side state live in
    /// this node, so a plain object is one allocation.
    Own(ObjectCore),
    /// A view of another node's object under a different class tag. Always
    /// points at an [`InstanceHome::Own`] node, which it keeps alive.
    Alias(crate::gc::Gc<InstanceAttrs>),
}

/// The storage of one object: its attribute cell and its side state.
#[derive(Debug)]
pub struct ObjectCore {
    /// The attribute cell: one lock per object, held inline.
    attributes: RwLock<AttrMap>,
    /// Per-object side state, allocated the first time something stores into
    /// it: a user-`WHICH` memo, a RakuAST base, a lazy attribute source, or
    /// `Attribute.get_value`'s lazy-init bookkeeping. Nearly every object
    /// never does.
    ///
    /// The `which` memo caches the identity string produced by a
    /// user-defined `WHICH` method. Raku's object identity (`===`, `eqv`,
    /// Set/Bag/Mix element keys, object hash keys) is `.WHICH`-based, and a
    /// class may override `WHICH` to give its instances *value* semantics.
    /// Computing that answer means running user Raku code, which the pure
    /// value layer cannot do, so the interpreter deposits the answer here and
    /// the pure layer reads it; `None` means "this class does not override
    /// `WHICH`", and identity falls back to the per-object `id`.
    side: std::sync::OnceLock<Box<RwLock<lazy_attrs::InstanceSide>>>,
}

/// The shared scalar cell used by `:=`, closure capture, and other lvalue paths.
///
/// The constraint belongs to this cell, not to the variable name through which
/// it happens to be reached.  Keeping both pieces in one GC allocation makes a
/// typed scalar's `of` travel through aliases and survive lexical shadowing.
#[derive(Debug)]
pub struct ContainerCell {
    /// The held value: the writers' authority. Only reached through
    /// [`ContainerCell::lock`] / [`ContainerCell::get_mut`], which keep
    /// `published` in step with it (ADR-8069, `cell_publish`).
    slot: Mutex<Value>,
    /// The bits of `slot`'s word, a snapshot word or a sentinel (ADR-8069
    /// and its `bound` amendment, folded into one word by #21146;
    /// `cell_publish`). A payload-free word is read back as the cell's value
    /// once a second mutator thread exists; any other value's bits are only
    /// compared, so a holder of a value can ask "does the cell still hold
    /// this?" without the mutex (`cell_bound`).
    published: std::sync::atomic::AtomicU64,
    /// The cell's name, readonly code and flags, and the side box holding
    /// the fields almost no cell gives a value: the `of`-constraint, the
    /// QuantHash weight, the `is default` value and the snapshot counters
    /// (ADR-19505 option C, #21146; `cell_meta`).
    ///
    /// The readonly code says why assignment through this cell is refused
    /// ([`encode_readonly_kind`]; 0 when it is writable). Two shapes set it.
    /// An element BOUND to a bare value rather than to a container
    /// (`%h.BIND-KEY($k, 42)`): raku stores the value itself there, so a later
    /// assignment to that element dies with "Cannot assign to an immutable
    /// value". And a *binding cell* (ADR-11142 §2.3): a variable bound straight
    /// to a value (`my $x := 42`, `my $t := Int`) whose readonly kind has to
    /// reach a writer in another frame, so it travels with the binding instead
    /// of living in a name-keyed registry. A captured variable's cell may also
    /// hold [`DECIDED_WRITABLE`] (see [`Self::set_binding_decision`]).
    ///
    /// The `is default(...)` value is what a `Nil` store through this cell
    /// decays to (ADR-0049); like the `of`-type it is part of rakudo's
    /// `$!descriptor`, so it belongs to the container (#9831). The name is the
    /// variable the container was declared as (`$a`), rakudo's
    /// `$!descriptor.name`, which `.VAR.name` reports through every alias
    /// (#11196); the first site that names it wins. A QuantHash weight cell is
    /// lvalue-like but zero removes its key, so `.values` views keep the
    /// marker. `DECLARED_UNTYPED` is set by the site that made the cell from a
    /// variable's own slot after finding it untyped (#12007); unset means
    /// unknown. `NATIVE_TYPED` is set when the `of`-type is native
    /// (ADR-15309). `SIDE_EDGES` is set (never cleared) before the QuantHash
    /// weight, the default or the constraint's descriptor hook (ADR-20492) is
    /// first given a value, so the cycle collector's acyclicity check skips
    /// their locks (#19323).
    meta: cell_meta::CellMeta,
}

#[derive(Debug, Clone)]
pub struct QuantHashWeightRef {
    /// The container (a `ContainerRef`) of the mutable QuantHash whose weight
    /// this cell views; the weight store replaces the QuantHash inside it.
    pub source: Value,
    pub key: Value,
}

/// A cell's `of`-type, plus where it came from.
///
/// Rakudo keeps both on one `$!descriptor`, and both are observable: the type
/// decides whether an assignment is legal, and the origin decides which message
/// the failure gets. A typed scalar's cell (`my Int $x`) reports "in assignment
/// to $x"; an ELEMENT's cell reports "for an element of @a" and names the
/// container, not the alias the write came through.
#[derive(Debug, Clone)]
pub struct CellConstraint {
    /// The `of`-type the cell enforces on assignment.
    pub ty: String,
    /// Set when this cell is an *element* of a container: the container's
    /// display name, as raku's "for an element of ..." wording spells it.
    /// `array_slot_ref`/`hash_slot_ref` seed it with the bare sigil (`@`/`%`),
    /// which is exactly what raku prints for an anonymous container; a
    /// promotion site that knows the source variable overwrites it with the
    /// real name.
    pub element_of: Option<String>,
    /// The variable name the cell was promoted from, when a promotion site knew
    /// it. Rakudo's `$!descriptor` carries the name for exactly this reason: a
    /// scalar's type-check failure reads "in assignment to $a" even when the
    /// write arrived through an alias or another frame. `None` keeps the older,
    /// nameless wording for a cell whose origin is genuinely anonymous.
    pub assign_to: Option<String>,
    /// The attribute's `where` clause when the cell is a container handed out
    /// for a declared attribute (`Attribute.auto_viv_container`). Rakudo's
    /// descriptor carries the whole constraint, so a store through the cell
    /// checks the clause as well as `ty`.
    pub where_check: Option<std::sync::Arc<CellWhere>>,
    /// A custom `$!descriptor` bound onto the cell (ADR-20492): an object that
    /// is not one of the standard descriptor classes. Every store through the
    /// cell runs the descriptor protocol against it (`cell_descriptor_hook`).
    pub hook: Option<Value>,
}

/// A `where` predicate a cell enforces, with the scope it was written in (the
/// compunit and package its names resolve against).
#[derive(Debug, Clone)]
pub struct CellWhere {
    pub pred: crate::opcode::DeclTraitArg,
    pub package: Symbol,
    pub unit: Option<Symbol>,
}

impl ContainerCell {
    pub fn new(value: Value) -> Self {
        let published = std::sync::atomic::AtomicU64::new(value.nanbox_bits());
        Self {
            slot: Mutex::new(value),
            published,
            meta: cell_meta::CellMeta::new(),
        }
    }

    /// The side box, if the cell has one (`cell_meta`).
    // Cost: O(1).
    #[inline]
    fn extras(&self) -> Option<&cell_meta::CellExtras> {
        self.meta.extras()
    }

    /// The word holding the side box, through `&mut`.
    // Cost: O(1).
    fn meta_mut(&mut self) -> &mut cell_meta::CellMeta {
        &mut self.meta
    }

    /// The side box, allocated first if the cell has none.
    // Cost: O(1); one allocation the first time.
    fn extras_or_init(&self) -> &cell_meta::CellExtras {
        self.meta.extras_or_init()
    }

    /// The cell's `of`-constraint record, if it has one.
    // Cost: O(1); one lock when the cell has a side box.
    fn constraint_arc(&self) -> Option<Arc<CellConstraint>> {
        self.extras()?.constraint.lock().unwrap().clone()
    }

    /// Store `constraint` as the cell's `of`-constraint record.
    // Cost: O(1); one allocation when the cell has no side box yet.
    fn set_constraint(&self, constraint: CellConstraint) {
        self.note_constraint_type(&constraint.ty);
        *self.extras_or_init().constraint.lock().unwrap() = Some(Arc::new(constraint));
    }

    /// Whether the QuantHash weight or the default may hold a value (see
    /// `meta`'s `SIDE_EDGES`).
    // Cost: O(1).
    #[inline]
    pub fn may_have_side_edges(&self) -> bool {
        self.meta.bits() & cell_meta::SIDE_EDGES != 0
    }

    // Cost: O(1).
    #[inline]
    fn note_side_edge(&self) {
        self.meta.set_flag(cell_meta::SIDE_EDGES, true);
    }

    /// Record that this cell was made from a variable declared without a type
    /// (see `declared_untyped`). Deliberately not [`CELL_METADATA_SEEN`]: it
    /// is not an `of` constraint and no store path consults it.
    // Cost: O(1).
    pub fn mark_declared_untyped(&self) {
        self.meta.set_flag(cell_meta::DECLARED_UNTYPED, true);
    }

    /// Whether the site that made this cell saw its variable declared untyped.
    // Cost: O(1).
    pub fn is_declared_untyped(&self) -> bool {
        self.meta.bits() & cell_meta::DECLARED_UNTYPED != 0
    }

    /// Whether this cell's `of`-type is a native type (ADR-15309).
    // Cost: O(1), one atomic load (two for a cell with a side box).
    #[inline]
    pub fn is_native_typed(&self) -> bool {
        self.meta.bits() & cell_meta::NATIVE_TYPED != 0
    }

    /// The native `of`-type name of this cell, `None` unless it is native.
    // Cost: O(1) for a non-native cell; one lock and a clone otherwise.
    pub fn native_type_name(&self) -> Option<String> {
        if !self.is_native_typed() {
            return None;
        }
        self.constraint_arc().map(|c| c.ty.clone())
    }

    /// Record the native marker for the `of`-type just stored on this cell.
    fn note_constraint_type(&self, type_name: &str) {
        self.meta.set_flag(
            cell_meta::NATIVE_TYPED,
            crate::native_types::native_family(type_name).is_some(),
        );
    }

    /// Record the declared name of the variable this cell is the container of,
    /// unless an earlier site already did (the original declaration wins over
    /// any alias it later reaches).
    // Cost: O(1).
    pub fn name_once(&self, name: crate::symbol::Symbol) {
        self.meta.name_once(name);
    }

    /// The declared name of the variable this cell is the container of.
    // Cost: O(1).
    pub fn descriptor_name(&self) -> Option<crate::symbol::Symbol> {
        cell_meta::name_of(self.meta.bits())
    }

    /// A read-only argument with a computed diagnostic name. Interning
    /// every possible subscript would retain them for the process lifetime.
    // Cost: O(1).
    pub fn named_operand(value: Value, name: String) -> Self {
        let cell = Self::new_readonly(value);
        let _ = cell.meta.extras_or_init().operand_name.set(name);
        cell
    }

    // Cost: O(1).
    pub fn operand_name(&self) -> Option<&str> {
        self.meta.extras()?.operand_name.get().map(String::as_str)
    }

    /// A cell holding a bare value bound into an element (see `readonly`).
    pub fn new_readonly(value: Value) -> Self {
        READONLY_CELL_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
        let cell = Self::new(value);
        cell.store_readonly_code(encode_readonly_kind(crate::ast::ReadonlyKind::Immutable));
        cell
    }

    /// A binding cell for a variable bound straight to `value`, carrying the
    /// binding's readonly `kind` (see `readonly`, ADR-11142 §2.3).
    // Cost: O(1).
    pub fn new_readonly_binding(value: Value, kind: crate::ast::ReadonlyKind) -> Self {
        READONLY_BINDING_CELL_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
        let cell = Self::new(value);
        cell.store_readonly_code(encode_readonly_kind(kind));
        cell
    }

    /// Whether assignment through this cell must be refused.
    // Cost: O(1).
    pub fn is_readonly(&self) -> bool {
        self.readonly_kind().is_some()
    }

    /// Record that this cell is a variable's binding whose writability its
    /// declaring frame has decided: `None` means writable, `Some(kind)` refused
    /// for that reason (ADR-11142 §2.3). A cell no frame decided for answers
    /// nothing, and a free-variable write through it still asks the registry.
    // Cost: O(1).
    pub fn set_binding_decision(&self, kind: Option<crate::ast::ReadonlyKind>) {
        READONLY_BINDING_CELL_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
        let code = kind.map_or(DECIDED_WRITABLE, encode_readonly_kind);
        self.store_readonly_code(code);
    }

    /// Decide a cell that nobody decided for writable. Only a check that found
    /// a read-only mark on the variable's name asks for this, so it does not
    /// turn on [`readonly_binding_cells_possible`].
    // Cost: O(1).
    pub fn decide_writable_if_undecided(&self) {
        if self.binding_decision().is_none() {
            self.store_readonly_code(DECIDED_WRITABLE);
        }
    }

    /// Store the readonly code (see `meta`).
    // Cost: O(1) expected.
    fn store_readonly_code(&self, code: u8) {
        self.meta
            .update(|bits| cell_meta::with_readonly(bits, code));
    }

    /// The readonly code (see `meta`).
    // Cost: O(1).
    #[inline]
    fn readonly_code(&self) -> u8 {
        cell_meta::readonly_of(self.meta.bits())
    }

    /// The writability this cell's declaring frame decided for the binding:
    /// `None` when nobody decided, `Some(None)` writable, `Some(Some(kind))`
    /// readonly for `kind`. See [`Self::set_binding_decision`].
    // Cost: O(1).
    pub fn binding_decision(&self) -> Option<Option<crate::ast::ReadonlyKind>> {
        match self.readonly_code() {
            0 => None,
            DECIDED_WRITABLE => Some(None),
            code => Some(decode_readonly_kind(code)),
        }
    }

    /// Why assignment through this cell is refused, or `None` when it is
    /// writable.
    // Cost: O(1).
    pub fn readonly_kind(&self) -> Option<crate::ast::ReadonlyKind> {
        decode_readonly_kind(self.readonly_code())
    }

    /// Record the container's `is default(...)` value (see `default`).
    // Cost: O(1).
    pub fn set_default(&self, value: Value) {
        CELL_METADATA_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
        self.note_side_edge();
        *self.extras_or_init().default.lock().unwrap() = Some(value);
    }

    /// The container's `is default(...)` value, if it has one.
    // Cost: O(1).
    pub fn default_value(&self) -> Option<Value> {
        self.extras()?.default.lock().unwrap().clone()
    }

    /// Record the `.VAR` descriptor a role was mixed into
    /// (`$x.VAR does R`), so every alias of this container sees it (#22983).
    // Cost: O(1); one allocation when the cell has no side box yet.
    pub fn set_var_mixin(&self, descriptor: Value) {
        self.note_side_edge();
        let mut slot = self
            .extras_or_init()
            .var_mixin
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *slot = Some(descriptor);
    }

    /// The mixed-in `.VAR` descriptor [`Self::set_var_mixin`] recorded.
    // Cost: O(1).
    pub fn var_mixin(&self) -> Option<Value> {
        if !self.may_have_side_edges() {
            return None;
        }
        self.extras()?
            .var_mixin
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }
}

/// Set once any cell has been given its own `of` constraint or `is default`
/// ([`register_container_constraint`] and kin, [`ContainerCell::set_default`])
/// or made a QuantHash weight cell ([`register_quanthash_weight_ref`]), so an element assignment skips looking for such a cell under its target in
/// the common program that never makes one.
static CELL_METADATA_SEEN: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Whether a cell carrying its own constraint or default may exist anywhere.
/// See [`CELL_METADATA_SEEN`].
#[inline]
pub fn cell_metadata_possible() -> bool {
    CELL_METADATA_SEEN.load(std::sync::atomic::Ordering::Relaxed)
}

/// Set once any [`ContainerCell::new_readonly`] cell has been created, so the
/// hot element-assignment paths skip probing for one in the common program
/// that never binds a bare value into an element.
static READONLY_CELL_SEEN: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Whether a read-only element cell may exist anywhere. See
/// [`READONLY_CELL_SEEN`].
#[inline]
pub fn readonly_cells_possible() -> bool {
    READONLY_CELL_SEEN.load(std::sync::atomic::Ordering::Relaxed)
}

/// Set once any [`ContainerCell::new_readonly_binding`] cell has been created,
/// so a by-name assignment skips resolving its binding in the common program
/// that never binds a variable straight to a value.
static READONLY_BINDING_CELL_SEEN: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Whether a readonly binding cell may exist anywhere. See
/// [`READONLY_BINDING_CELL_SEEN`].
#[inline]
pub fn readonly_binding_cells_possible() -> bool {
    READONLY_BINDING_CELL_SEEN.load(std::sync::atomic::Ordering::Relaxed)
}

/// The cell's readonly code (kept in `ContainerCell::meta`) for a binding its declaring frame
/// decided is writable (see [`ContainerCell::set_binding_decision`]). Not a
/// `ReadonlyKind`: [`decode_readonly_kind`] maps it to `None`.
const DECIDED_WRITABLE: u8 = 6;

fn encode_readonly_kind(kind: crate::ast::ReadonlyKind) -> u8 {
    use crate::ast::ReadonlyKind;
    match kind {
        ReadonlyKind::Alias => 1,
        ReadonlyKind::Immutable => 2,
        ReadonlyKind::ImmutableValue => 3,
        ReadonlyKind::ImmutableDeep => 4,
        ReadonlyKind::TypeObject => 5,
    }
}

fn decode_readonly_kind(code: u8) -> Option<crate::ast::ReadonlyKind> {
    use crate::ast::ReadonlyKind;
    Some(match code {
        0 => return None,
        1 => ReadonlyKind::Alias,
        2 => ReadonlyKind::Immutable,
        3 => ReadonlyKind::ImmutableValue,
        4 => ReadonlyKind::ImmutableDeep,
        5 => ReadonlyKind::TypeObject,
        _ => return None,
    })
}

/// Mark a transient cell yielded by a mutable QuantHash `.values` view.
pub fn register_quanthash_weight_ref(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
    source: Value,
    key: Value,
) {
    CELL_METADATA_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
    cell.note_side_edge();
    *cell.extras_or_init().quanthash_weight.lock().unwrap() =
        Some(QuantHashWeightRef { source, key });
}

/// Return the dedicated QuantHash writeback information for `cell`, if any.
pub fn quanthash_weight_ref(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
) -> Option<QuantHashWeightRef> {
    cell.extras()?.quanthash_weight.lock().unwrap().clone()
}

/// Record that the `ContainerRef` cell `cell` has the `of`-type `type_name`.
pub fn register_container_constraint(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
    type_name: &str,
) {
    CELL_METADATA_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
    cell.set_constraint(CellConstraint {
        ty: type_name.to_string(),
        element_of: None,
        assign_to: None,
        where_check: None,
        hook: None,
    });
}

/// Like [`register_container_constraint_named`], and the cell also enforces
/// `check`, the `where` clause of the attribute `name`.
// Cost: O(1).
pub fn register_container_where(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
    type_name: &str,
    name: Option<&str>,
    check: CellWhere,
) {
    CELL_METADATA_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
    cell.set_constraint(CellConstraint {
        ty: type_name.to_string(),
        element_of: None,
        assign_to: name.map(str::to_string),
        where_check: Some(std::sync::Arc::new(check)),
        hook: None,
    });
}

/// Like [`register_container_constraint`], but records the variable name the
/// cell was promoted from so a later failure can say "in assignment to $name".
pub fn register_container_constraint_named(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
    type_name: &str,
    name: &str,
) {
    CELL_METADATA_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
    cell.set_constraint(CellConstraint {
        ty: type_name.to_string(),
        element_of: None,
        assign_to: Some(name.to_string()),
        where_check: None,
        hook: None,
    });
}

/// Record that `cell` is an ELEMENT of a container whose `of`-type is
/// `type_name` and whose display name is `owner` — ADR-0036 slice 4. The owner
/// only shapes the error message; the check itself is `type_name`'s.
pub fn register_element_constraint(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
    type_name: &str,
    owner: &str,
) {
    CELL_METADATA_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
    cell.set_constraint(CellConstraint {
        ty: type_name.to_string(),
        element_of: Some(owner.to_string()),
        assign_to: None,
        where_check: None,
        hook: None,
    });
}

/// Name the container `cell` is an element of, when it is one and the promotion
/// site recorded a better name than the bare sigil.
pub fn retag_element_owner(cell: &crate::gc::Gc<crate::value::ContainerCell>, owner: &str) {
    let Some(extras) = cell.extras() else {
        return;
    };
    if let Some(c) = extras.constraint.lock().unwrap().as_mut()
        && c.element_of.is_some()
    {
        Arc::make_mut(c).element_of = Some(owner.to_string());
    }
}

/// Look up the `of`-type constraint of a `ContainerRef` cell, if any.
pub fn lookup_container_constraint(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
) -> Option<String> {
    cell.constraint_arc().map(|c| c.ty.clone())
}

/// The class `.VAR` reports for a reflected cell: `Scalar`, or the native
/// reference class of a cell declared with a native type (`UIntLexRef` for a
/// `byte` cell, #15853).
// Cost: O(1); one lock for a cell that carries a native type.
pub fn container_view_class(cell: &crate::gc::Gc<crate::value::ContainerCell>) -> &'static str {
    cell.native_type_name()
        .and_then(|ty| crate::native_types::native_lex_ref_class(&ty))
        .unwrap_or("Scalar")
}

/// Look up the full constraint record — the `of`-type together with the
/// container name to blame in an element type-check failure.
pub fn lookup_cell_constraint(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
) -> Option<CellConstraint> {
    cell.constraint_arc().as_deref().cloned()
}

/// [`lookup_cell_constraint`] for a store, shared rather than copied: the
/// constraint's two `String`s were cloned out of the lock (an allocation
/// pair) on every store through the cell. `None` both when the cell has no
/// constraint and when its constraint checks nothing -- an `Any` or `Mu` type
/// with no `where` clause, which accepts every value unchanged.
// Cost: O(1): one lock and a reference-count bump.
pub fn lookup_cell_constraint_unless_trivial(
    cell: &crate::gc::Gc<crate::value::ContainerCell>,
) -> Option<Arc<CellConstraint>> {
    let guard = cell
        .extras()?
        .constraint
        .lock()
        .unwrap_or_else(|e| e.into_inner());
    let c = guard.as_ref()?;
    if matches!(c.ty.as_str(), "Any" | "Mu") && c.where_check.is_none() && c.hook.is_none() {
        return None;
    }
    Some(Arc::clone(c))
}

/// Mark a `ContainerRef` cell as frozen (read-only) — see `Pair.freeze`. A
/// frozen cell still reads its value normally but rejects any assignment with
/// `X::Assignment::RO`, matching `Pair.freeze`'s "removes the value from its
/// Scalar container" semantics (the value can no longer be reassigned).
///
/// The mark lives on the cell (`meta`'s `FROZEN`). It used to be the cell's
/// address in a process-wide set, which a later cell allocated at a freed
/// frozen cell's address inherited (#21146).
// Cost: O(1).
pub fn mark_container_frozen(cell: &crate::gc::Gc<crate::value::ContainerCell>) {
    cell.meta.set_flag(cell_meta::FROZEN, true);
}

/// Whether the given `ContainerRef` cell has been frozen (read-only).
// Cost: O(1).
pub fn is_container_frozen(cell: &crate::gc::Gc<crate::value::ContainerCell>) -> bool {
    cell.meta.bits() & cell_meta::FROZEN != 0
}

/// What a copy of the owner of `held` holds in its place: for a container, a
/// new one of the same type with the same value. A frozen container and the
/// weight of a quant hash are no `Scalar` of the owner's and stay shared.
// Cost: O(1).
pub fn container_for_copy(held: &Value) -> Value {
    let ValueView::ContainerRef(cell) = held.view() else {
        return held.clone();
    };
    if is_container_frozen(&cell) || quanthash_weight_ref(&cell).is_some() {
        return held.clone();
    }
    let copy = crate::gc::Gc::new(ContainerCell::new(held.deref_container()));
    if let Some(constraint) = cell.constraint_arc() {
        copy.set_constraint((*constraint).clone());
    }
    Value::ContainerRef(copy)
}

/// Build a fresh read-only (frozen) `ContainerRef` holding `value`, optionally
/// carrying an `of`-type constraint. Backs `Pair.freeze`.
pub fn make_frozen_container(value: Value, constraint: Option<&str>) -> Value {
    let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(value));
    if let Some(c) = constraint {
        register_container_constraint(&cell, c);
    }
    mark_container_frozen(&cell);
    Value::ContainerRef(cell)
}

/// Write `map` into `cell`, deferring if the current thread already holds a read
/// guard on it.
///
/// If this thread is mid-read of the cell, a blocking write would self-deadlock
/// (the `RwLock` is not reentrant): this happens when an attribute writeback runs
/// while an outer call frame on the same thread still holds an `as_map()` borrow
/// on this instance (e.g. the `$obj.attr = v` accessor, whose let-chain
/// condition keeps the guard alive across the write-back). We can't skip the
/// write (it may be a real mutation, not a no-op), so we *defer* it: queue it in
/// `PENDING_CELL_WRITES` and apply it when the last read guard on the cell drops.
///
/// When this thread is *not* reading the cell we take a blocking write lock,
/// which is required for correctness under genuine cross-thread contention
/// (e.g. concurrent `cas` on a shared instance attribute must not drop updates).
fn write_cell_respecting_reads(cell: &AttrCell, write: PendingWrite) {
    let addr = cell_addr(cell);
    if HELD_READ_CELLS.with(|c| c.borrow().contains(&addr)) {
        PENDING_CELL_WRITES.with(|p| p.borrow_mut().push((addr, write)));
        note_pending_cell_write_pushed();
        return;
    }
    write.apply(&mut write_attrs(cell));
}

/// Recover the map from a poisoned lock instead of propagating the panic. A
/// poisoned attribute lock only means some thread panicked mid-mutation; the
/// map itself is still a valid `HashMap`, and matching the codebase's other
/// `lock().unwrap()` sites would just turn a poison into a second panic.
fn read_attrs(cell: &RwLock<AttrMap>) -> AttrReadGuard<'_> {
    let guard = cell.read().unwrap_or_else(|e| e.into_inner());
    AttrReadGuard::new(guard, cell)
}

fn write_attrs(cell: &RwLock<AttrMap>) -> std::sync::RwLockWriteGuard<'_, AttrMap> {
    cell.write().unwrap_or_else(|e| e.into_inner())
}

thread_local! {
    /// One shared empty [`SubData::params`] / [`SubData::param_defs`] per
    /// thread. `Arc::new(Vec::new())` does not allocate the `Vec`, but it does
    /// allocate the `Arc`'s control block — once per closure creation on the
    /// signature-less paths (`MakeBlockClosure`, `MakeAnonSub`), which is
    /// exactly what sharing the field was meant to avoid.
    static EMPTY_PARAMS: Arc<Vec<String>> = Arc::new(Vec::new());
    static EMPTY_PARAM_DEFS: Arc<Vec<ParamDef>> = Arc::new(Vec::new());
}

/// The shared empty parameter-name list; see [`EMPTY_PARAMS`].
pub fn empty_params() -> Arc<Vec<String>> {
    EMPTY_PARAMS.with(Arc::clone)
}

/// The shared empty parameter-description list; see [`EMPTY_PARAMS`].
pub fn empty_param_defs() -> Arc<Vec<ParamDef>> {
    EMPTY_PARAM_DEFS.with(Arc::clone)
}

pub fn next_instance_id() -> u64 {
    INSTANCE_ID_COUNTER.fetch_add(1, Ordering::Relaxed)
}

/// Whether `id` came from [`next_instance_id`] rather than from a cell's
/// address (ADR-0057 derives a reflection's id from its cell). Counter ids
/// are below the counter's current value; a heap address is never that
/// small (#22042).
// Cost: O(1).
pub fn is_counter_instance_id(id: u64) -> bool {
    id < INSTANCE_ID_COUNTER.load(Ordering::Relaxed)
}

pub fn take_pending_instance_destroys() -> Vec<PendingInstanceDestroy> {
    PENDING_INSTANCE_DESTROYS.with(|pending| std::mem::take(&mut *pending.borrow_mut()))
}

/// Drop every `Gc`-bearing value held in this thread's thread-local state.
///
/// Worker threads accumulate `Gc` `Value`s in thread-local registries
/// (`PENDING_INSTANCE_DESTROYS`, `FAILURE_PENDING_REGISTRY`). Rust runs a
/// thread's TLS destructors *after* the thread closure returns — i.e. after the
/// worker's `WorkerGuard` has already called `exit_mutator_worker` and
/// unregistered the thread from the GC's stop-the-world accounting. A collector
/// on another thread could then achieve STW (believing this thread gone) and run
/// trial deletion while libc's TLS teardown concurrently drops these `Gc`s —
/// corrupting the scan's refcount bookkeeping (freeing a live node). Draining
/// them HERE, while the worker is still registered, closes that window: the drop
/// happens under the normal counted-mutator discipline (a collector defers for
/// this thread), and the later TLS destructor frees only empty collections. The
/// leftover DESTROY items are not dropped: they move to
/// [`orphan_destroys`], and the next interpreter that drains runs them.
pub fn drop_thread_local_gc_state() {
    // ADR-0105 D3: a task end or thread exit is a yield — release any
    // user-scheduler dispatcher still lending this thread its turn, while the
    // thread is still registered (the release drops `Gc` promise handles).
    promise_wake::release_borrowed_wakes();
    // Take each collection OUT of its RefCell before dropping it: an element's
    // `Drop` re-enters these same thread-locals (an instance's `finalize_destroy`
    // pushes to PENDING_INSTANCE_DESTROYS), so dropping in place while holding the
    // `borrow_mut` would double-borrow the RefCell and panic — and a panic in a
    // Drop during thread teardown aborts the process. Suppress the re-entrant
    // DESTROY queuing too, so the drain terminates instead of re-filling the queue.
    set_in_destroy_handler(true);
    // This thread has no interpreter left to run its queued DESTROYs: hand
    // them to the next interpreter that drains (#19546). Moving them drops
    // nothing, so no handler re-enters here.
    let pending = PENDING_INSTANCE_DESTROYS
        .try_with(|pending| std::mem::take(&mut *pending.borrow_mut()))
        .unwrap_or_default();
    orphan_destroys::adopt(pending);
    let failures = FAILURE_PENDING_REGISTRY
        .try_with(|reg| std::mem::take(&mut *reg.borrow_mut()))
        .unwrap_or_default();
    drop(failures);
    set_in_destroy_handler(false);
}

// Global registry for Failure handled state. Maps Failure instance IDs to
// their handled flag. This allows the handled state to be shared across
// all clones of a Failure value (which share the same `id`).
thread_local! {
    static FAILURE_HANDLED_REGISTRY: RefCell<HashMap<u64, bool>> = RefCell::new(HashMap::new());
}

/// Mark a Failure as handled by its instance id.
pub fn mark_failure_handled(id: u64) {
    FAILURE_HANDLED_REGISTRY.with(|reg| {
        reg.borrow_mut().insert(id, true);
    });
}

/// Set the handled state of a Failure by its instance id.
pub fn set_failure_handled(id: u64, handled: bool) {
    FAILURE_HANDLED_REGISTRY.with(|reg| {
        reg.borrow_mut().insert(id, handled);
    });
}

/// Check if a Failure is handled by its instance id.
/// Returns None if the id is not in the registry (meaning check the attribute).
pub fn is_failure_handled(id: u64) -> Option<bool> {
    FAILURE_HANDLED_REGISTRY.with(|reg| reg.borrow().get(&id).copied())
}

// Global registry of all live Failure values, used to implement $!.pending.
// Maps Failure instance IDs to the Failure Value itself.
thread_local! {
    static FAILURE_PENDING_REGISTRY: RefCell<HashMap<u64, Value>> = RefCell::new(HashMap::new());
}

/// Register a Failure value in the pending registry.
pub fn register_pending_failure(id: u64, value: Value) {
    FAILURE_PENDING_REGISTRY.with(|reg| {
        reg.borrow_mut().insert(id, value);
    });
}

/// Return all pending (tracked) Failure values.
pub fn get_pending_failures() -> Vec<Value> {
    FAILURE_PENDING_REGISTRY.with(|reg| reg.borrow().values().cloned().collect())
}

#[derive(Debug, Clone, Copy, PartialEq, serde::Serialize, serde::Deserialize)]
pub enum JunctionKind {
    Any,
    All,
    One,
    None,
}

#[derive(Debug, Clone)]
pub struct SubData {
    pub package: Symbol,
    pub name: Symbol,
    /// The signature's parameter *names*, shared. Like [`Self::body`] below,
    /// this is pool-owned and immutable: a closure literal's `params` are a
    /// pure function of the `SubDecl`/`Block` it was created from, so cloning
    /// the `Vec<String>` per creation bought nothing but a `String` allocation
    /// per parameter. `CompiledCode::closure_signature` builds the `Arc` once
    /// per `stmt_pool` slot and every later creation is an `Arc` bump.
    pub params: Arc<Vec<String>>,
    /// The signature's parameter descriptions, shared for the same reason as
    /// [`Self::params`] — and with far more to gain: `ParamDef` is fat (a
    /// `String` name, an `Option<Expr>` default, a nested `Vec<ParamDef>`
    /// sub-signature, a `Vec<String>` of traits), so the per-creation clone
    /// was O(signature size) with a large constant. Measured on a
    /// `-> $a, $b, … { … }` literal built in a loop, each extra parameter cost
    /// ~1100 instructions on *every* creation before this was shared.
    pub param_defs: Arc<Vec<ParamDef>>,
    /// The block's AST, shared. Closure creation happens once per `.map({...})`
    /// CALL, so a `Vec<Stmt>` here meant deep-cloning the whole body every time
    /// -- 5.9us per creation for a 29-statement block, and O(body) for any
    /// realistic one. The body is never mutated through a `SubData`, so it is
    /// shared instead: `CompiledCode::closure_body_arc` builds the `Arc` once
    /// per stmt-pool slot and every later creation is an `Arc` bump.
    pub body: std::sync::Arc<Vec<Stmt>>,
    pub is_rw: bool,
    pub is_raw: bool,
    pub env: Env,
    /// The frame record (`self`, `?CLASS`, `?ROLE`) of the method this closure
    /// was created in, if it was created in one. The closure's call pushes a
    /// copy, so a `self` in its body is its creator's, whichever method runs
    /// it (ADR-14843).
    pub fixtures: Option<crate::value::frame_fixtures::FrameFixtures>,
    pub assumed_positional: Vec<Value>,
    pub assumed_named: ValueMap,
    pub id: u64,
    /// True for the direct executable body (`Code.$!do` / MVMCode), which
    /// bypasses a routine's wrap chain. The NQP representation test reads
    /// this same fact; it must not be inferred from a second marker.
    pub is_direct_code: bool,
    /// Whether this value was built again from its declaration without the id
    /// of the registration it stands for: its [`Self::id`] says nothing, and
    /// `===` goes by the declaration's name.
    pub is_rebuilt: bool,
    /// The label of the loop that calls this block: `.map(&block, :label(L))`
    /// takes the `next`, `last` and `redo` of `L` its block raises.
    pub loop_label: Option<Symbol>,
    /// When true, this sub has an explicit empty signature `()` and should reject any arguments.
    pub empty_sig: bool,
    /// When true, this sub is a bare block `{ ... }` (not a pointy block or named sub).
    /// Bare blocks have an implicit `$_` parameter with default from outer scope.
    pub is_bare_block: bool,
    /// Pre-compiled bytecode for this closure (if compiled).
    pub compiled_code: Option<Arc<CompiledCode>>,
    /// Compiled functions this closure/block body directly declares as nested
    /// `sub`s, copied from `compiled_code.compiled_fns` at construction time.
    /// A dispatch site invoking this Sub's `compiled_code` should prefer this
    /// table over whatever `CompiledFns` the CALLER's frame happens to have in
    /// scope, the same way a routine `Sub` prefers `compiled_routine`'s own
    /// `compiled_fns` — otherwise a nested `sub` declared inside a captured
    /// block invoked from a foreign compilation unit (e.g. an imported
    /// module's own compiled code calling a `&block`-typed parameter) cannot
    /// resolve its own `RegisterSub` bytecode (ADR-0019 C6e-3c; see
    /// `todo/deep/c6e-legacy-body-drop-blocked-by-gate-rejected-shapes.md`).
    pub compiled_fns: Option<Arc<crate::opcode::CompiledFns>>,
    /// The registry routine this code object *is*, when it was built from a
    /// declared routine rather than from a closure-creation op — `&foo`, a
    /// `.candidates` entry, a `nextsame` candidate, an operator fallback, a
    /// `.wrap` target, a `Method` object.
    ///
    /// Such a Sub used to be executable only as the AST body copied into
    /// [`Self::body`]: every dispatch either walked it or re-compiled it on the
    /// fly. Carrying the routine's own `CompiledFunction` instead makes the code
    /// object bytecode-backed, which is what lets the sub declaration plan stop
    /// shipping an executable AST (ADR-0019 C6c).
    ///
    /// Kept SEPARATE from `compiled_code` because the two are invoked under
    /// different calling conventions: `compiled_code` is closure bytecode bound
    /// through `call_compiled_closure` (upvalues aligned with `upvalue_syms`),
    /// while this is routine bytecode whose parameter binding is described by
    /// `CompiledFunction::param_local_slots` / `named_call_plan`. Dispatch reads
    /// this one only where it would otherwise have compiled `body`.
    pub compiled_routine: Option<Arc<crate::opcode::CompiledFunction>>,
    /// When true, `compiled_code`/`compiled_fns` were NOT compiled by the
    /// closure/routine machinery above — they hold a standalone declaration-
    /// time-expression chunk (`Compiler::compile_decl_expr`, no signature, no
    /// `Return`-based call ABI), the way `.^attributes.build` wraps a
    /// non-literal attribute default so it can still be returned as a lazy
    /// `Code` object (ADR-0019 D2c-4). Dispatch must run such a chunk through
    /// `Interpreter::run_decl_code` (the same re-entrant entry
    /// `run_decl_expr` uses) instead of `call_compiled_closure`, which
    /// expects the closure calling convention and silently returns `Nil` for
    /// this shape. `body.is_empty()` looked like a cheap equivalent signal
    /// but is NOT reliable: an ordinary user sub with a literally empty body
    /// (`sub (Int $x) {}`) also satisfies it, and must still go through the
    /// closure calling convention (`call_compiled_closure`) to type-check and
    /// bind its (possibly typed) parameters — an early `t/exception-types.t`
    /// regression from trusting that signal caught this.
    pub is_decl_expr_thunk: bool,
    /// Source line number (1-based) where this block/sub was defined.
    pub source_line: Option<u32>,
    /// Source file path where this block/sub was defined (`None` = the main
    /// script). A symbol, because every closure creation records it and every
    /// closure call puts it on the routine frame it pushes (#8302, #23858).
    pub source_file: Option<Symbol>,
    /// Free variables that were declared in an enclosing *loop body* when this
    /// closure was created (see `VM::loop_local_vars`). Each loop iteration is a
    /// fresh binding, so at call time these names are read from this closure's own
    /// frozen captured `env` (overwriting the caller's current value) rather than
    /// the shared lexical name — Raku's per-iteration closure capture. Empty for
    /// non-loop closures and named subs.
    pub owned_captures: Vec<Symbol>,
    /// Free variables this closure captures that the CREATING frame vouched for
    /// (its `frame_authoritative` set): a never-written, lexically-authoritative
    /// value. Like `owned_captures` they are installed with overwrite semantics at
    /// call time (a same-named caller lexical must not shadow them), and they also
    /// re-seed this frame's `frame_authoritative` so the vouch cascades to deeper
    /// closures — the runtime counterpart of the compile-time
    /// `propagate_authoritative_down`, which does not reach a closure the inline
    /// `.map`/`.grep` fast path re-compiles. Kept SEPARATE from `owned_captures`
    /// because loop captures may be concurrently mutated (shared cells) and must
    /// NOT be propagated as authoritative — only these never-written names are.
    ///
    /// ADR-0055 slice 5 ablation (#14573): still a correctness gate, not a
    /// hint. Dropping the call-time install of these names breaks the
    /// `supply`/`whenever` callback tests under `t/concurrency/supply/`.
    pub authoritative_captures: Vec<Symbol>,
    /// Free variables this closure captures as a LIVE shared `ContainerRef`
    /// cell that a lexically enclosing routine (or a block inside it) owns: the
    /// nearest binding, though not a never-written one. The running frame
    /// vouches for them (`Interpreter::frame_authoritative`) only so a bare
    /// package/class-body `my` of the same name does not shadow them
    /// (`package_scope_lexical`, #11718). Unlike `authoritative_captures` they are
    /// never installed with overwrite and never suppress a write-back: the
    /// binding is written, and the cell carries the write.
    pub own_cell_captures: Vec<Symbol>,
    /// Captured upvalue array, aligned with `compiled_code.upvalue_syms`. Built at
    /// closure-creation time (after `box_captured_lexicals`). An entry is
    /// `Some(cell)` only when the captured lexical is a shared `ContainerRef` cell
    /// (a boxed, mutated-and-shared lexical): reading the cell tracks the
    /// creator's container, so the snapshot stays correct. A non-cell capture is
    /// `None` — it cannot be safely frozen by value (an enclosing scope may
    /// reassign it after capture, e.g. a closure created in a loop over a shared
    /// outer `$n`), so `GetUpvalue` falls back to a live by-name env read instead.
    /// Installed as `Interpreter::upvalues` on closure entry. Empty for closures
    /// with no upvalue-eligible free variables.
    pub upvalues: Vec<Option<Value>>,
    /// `lexical_fatal_mode` value captured at closure-creation time. When a
    /// closure is created inside a `use fatal` scope or a `try` body (not merely
    /// in a routine called from one, #11391), this is `true`; the pragma propagates
    /// into the closure so that Failures produced inside it (even via sub-closures
    /// evaluated lazily after the creating scope has exited) still throw.
    pub captured_fatal_mode: bool,
    /// Lazily-built [`ParamNameSyms`] for this code object — see
    /// [`SubData::param_name_syms`].
    pub param_name_syms_cache: std::sync::OnceLock<Arc<ParamNameSyms>>,
    /// Set on a closure clone whose body declares `state` variables: those
    /// live in the interpreter's store keyed by this clone's `id`, and the
    /// guard (shared by every Rust-level copy of this `SubData`) reports the
    /// id as dead when the last copy is dropped, so the store can release the
    /// clone's entries instead of keeping one per clone forever (#9504).
    pub _state_scope_guard: Option<Arc<crate::value::state_scope_reaper::StateScopeGuard>>,
    /// The readonly state, at creation, of the scalar free variables this code
    /// object WRITES: `Some` holds exactly those marked readonly then (a
    /// non-`is rw` parameter of the creating routine, a `:=`-bound alias) with
    /// their [`crate::ast::ReadonlyKind`]; every other written free variable
    /// was writable. `None` means the creation site recorded nothing (a
    /// hand-built code object, a routine with no written free variable) and
    /// the call leaves the registry alone.
    ///
    /// `Interpreter::readonly_vars` is keyed by bare name and follows the
    /// *dynamic* call stack, so a readonly parameter of whoever happens to be
    /// calling this code object would otherwise decide whether the captured
    /// variable of the same name may be assigned (#10389). Entering the code
    /// object reconciles the registry against this record instead
    /// (`Interpreter::reconcile_captured_readonly`).
    pub captured_readonly: Option<CapturedReadonly>,
    /// The routine's identity for `does` (ADR-11827): the roles composed into
    /// it, shared by every value of the same routine.
    pub routine_cell: RoutineCell,
    /// The execution context this closure was created in, whose routine
    /// tables its by-name calls resolve through when another thread runs it
    /// (#18135, `runtime::routine_context`). Unset for code objects not built
    /// by a closure-creation op.
    pub routine_ctx: RoutineContextHandle,
}

/// See [`SubData::captured_readonly`].
pub type CapturedReadonly = Arc<ReadonlySnapshot>;

/// The readonly marks a code object's (or method's) written free variables
/// must have while it runs. See `Interpreter::reconcile_captured_readonly`.
#[derive(Debug)]
pub struct ReadonlySnapshot {
    /// Names readonly in the recorded frame, with their kind. A written free
    /// variable absent here was writable there.
    pub marks: Box<[(Symbol, crate::ast::ReadonlyKind)]>,
    /// Taken when a *declaration* registered (a method, a top-level routine),
    /// not when the code object was created. Such a snapshot may predate a
    /// later `my $x := 42` in the same scope (top-level subs are hoisted), so
    /// an absent name only clears a parameter/loop-alias mark, never an
    /// immutable-kind one. A creation-time snapshot clears any absent mark.
    pub at_declaration: bool,
    /// For a block that writes its `$_` (`{ $_ = 0 }`): the readonly kind the
    /// topic had where the block was created, `Some(None)` when it was
    /// writable. Called with no argument, the block's `$_` is that scope's
    /// topic, so its caller's mark on `_` must not decide (#19067). `None`
    /// when nothing was recorded.
    pub topic: Option<Option<crate::ast::ReadonlyKind>>,
    /// The variables a closure only reads that name a value with no container
    /// where the closure was created (a raw parameter given `C.new`). The
    /// registry forgets that when the creating frame returns, and another
    /// thread never knew it, so `$x.VAR`, `=:=` and a further bind would find
    /// a Scalar there.
    pub bound_reads: Box<[(Symbol, crate::ast::ReadonlyKind)]>,
}

/// A code object's parameter names, interned once.
///
/// Every closure call names its parameters twice over: the binder binds each
/// one, and the exit writeback needs the set of names that are strictly
/// call-local so it never writes one back to the caller. Both used to work from
/// the `String` spellings, so a `-> $a { $a }` called in a loop re-interned
/// `"a"` on every single call — the largest single `Symbol::intern` bucket in
/// the closure-call profile of #8302.
///
/// A code object's signature is immutable after construction (`params` and
/// `param_defs` are pool-owned `Arc`s), so this is a pure function of it and is
/// built at most once per `SubData`.
#[derive(Debug)]
pub struct ParamNameSyms {
    /// Interned [`SubData::params`], index-parallel to it. Used by the legacy
    /// placeholder/pointy-block binding path, which has no `ParamDef`s to read
    /// `CompiledFunction::param_name_syms` from.
    pub params: Vec<Symbol>,
    /// Interned `param_defs[i].storage_name()`, index-parallel to
    /// [`SubData::param_defs`]: the general binder's baked parameter names.
    pub param_defs: Vec<Symbol>,
    /// Every name this signature binds call-locally: [`Self::params`], each
    /// `param_defs[i].name`, and the names bound by sub-signatures
    /// (`|c(Str $x)`). The exit writeback probes env keys against this set.
    pub call_local: rustc_hash::FxHashSet<Symbol>,
    /// Whether the **light closure bind** may serve this signature
    /// (`vm_closure_light_bind.rs`, #8335): every parameter is a bare
    /// identifier and there are no `ParamDef`s at all — the shape a pointy
    /// block (`-> $a { … }`) reaches the general binder's *legacy placeholder*
    /// branch with.
    ///
    /// For that shape the whole general bind reduces to "itemize the argument
    /// and store it under the parameter's key". Every other spelling has a
    /// branch of its own that the light bind does not reproduce, so each is
    /// refused here:
    ///
    /// * `^a` / `@^a` / `%^a` / `&^a` (positional placeholders) and `:a` /
    ///   `@:a` / `%:a` (named placeholders) take the placeholder arms, which
    ///   type-check, consume named arguments and publish twigil-less aliases;
    /// * `@x` / `%x` / `&x` / `\x` bind raw (no itemization), and `@x`
    ///   re-homes its value
    ///   (`crate::runtime::Interpreter::normalize_positional_param_value`);
    /// * `_` is the topic: exempt from itemization, and bound by the
    ///   implicit-topic machinery rather than here;
    /// * `@_` / `%_` are the legacy argument aggregates the binder publishes
    ///   itself;
    /// * `self` makes the binder mirror the binding onto the reserved lexical
    ///   key ([`crate::ast::param_names_declare_self_lexical`]);
    /// * a `__mutsu`-prefixed synthetic name (the `supply` block emitter) is
    ///   itemization-exempt.
    ///
    /// A signature carrying any `ParamDef` is out of scope by construction: it
    /// takes the general binder's *real* path, with defaults, type
    /// constraints, `where` clauses, traits and sub-signatures. The plain
    /// subset of those signatures is [`Self::light_def_params`].
    pub light_bindable: bool,
    /// The `ParamDef` twin of [`Self::light_bindable`] (#10702): `Some` when
    /// every `ParamDef` is an untyped, plain positional `$` parameter — at most
    /// `is raw`, no default, `where`, coercion, sub-signature or other trait —
    /// the shape a WhateverCode (`* + *`) and a multi-parameter pointy block
    /// (`-> $a, $b { … }`) have. Classified by
    /// [`crate::param_bind_shape::light_def_params`]; see there for what is refused.
    pub light_def_params: Option<Box<[crate::param_bind_shape::LightDefParam]>>,
    /// The signature with plain `@x` or `%x` parameters the light closure
    /// *call* serves ([`crate::param_bind_shape::light_call_params`]).
    pub light_call_params: Option<Box<[crate::param_bind_shape::LightDefParam]>>,
    /// The signature the light closure call serves once it has filled the
    /// optional and named parameters ([`crate::param_fill_shape`]).
    pub light_fill_params: Option<crate::param_fill_shape::LightFillParams>,
    /// The signature as the light closure call binds it after taking one
    /// argument apart (`-> ($a, $b)`).
    pub light_parts_params: Option<crate::param_parts_shape::LightPartsParams>,
    /// The signature as the light closure call binds it after packing the
    /// surplus arguments (`-> *@x`).
    pub light_slurpy_params: Option<crate::param_slurpy_shape::LightSlurpyParams>,
    /// The signature as the full closure entry's bind sees it
    /// ([`crate::closure_entry_params::entry_params`]), or `None` when that bind may not serve
    /// it; tried when the light binds decline.
    pub entry_params: Option<Box<[crate::closure_entry_params::EntryParam]>>,
    /// How the light closure *call* (#13286, `vm_closure_light_call.rs`) may
    /// bind a legacy-path signature [`Self::light_bindable`] refuses, settled
    /// from the names alone. Only that call reads it: its body reaches no
    /// name, so what the general binder does beyond storing the value -- the
    /// twigil-less alias and readonly mark of a placeholder, the topic rules
    /// of `_` -- has nothing to observe it.
    pub light_call_legacy: Option<LightCallLegacy>,
}

/// A legacy-path signature the light closure call binds although the light
/// closure bind does not (see [`ParamNameSyms::light_call_legacy`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LightCallLegacy {
    /// Every parameter is a `$^name` placeholder (`{ $^a + $^b }`). The
    /// binder stores them in sorted-name order, itemized like a plain `$x`.
    Placeholders,
    /// The one parameter is the topic `_` of a single-`*` WhateverCode
    /// (`* + 1`), which binds the argument as it is (`name_is_itemize_exempt`).
    Topic,
}

/// Whether a legacy-path parameter name is a bare identifier the light closure
/// bind may serve. See [`ParamNameSyms::light_bindable`] for what each rejected
/// shape would have needed instead.
fn is_light_bindable_param_name(name: &str) -> bool {
    let mut chars = name.chars();
    // Requiring an alphabetic first character covers the topic `_` and every
    // `__mutsu` synthetic name in one test, along with every sigil and twigil.
    match chars.next() {
        Some(c) if c.is_alphabetic() => {}
        _ => return false,
    }
    chars.all(|c| c.is_alphanumeric() || c == '_') && name != "self"
}

/// The `Symbol`-keyed twin of `Interpreter::collect_sub_signature_names`: every
/// name a sub-signature (`|c(Str $x)`) binds, including nested ones.
fn collect_sub_signature_syms(
    sub_sig: &Option<Vec<ParamDef>>,
    names: &mut rustc_hash::FxHashSet<Symbol>,
) {
    if let Some(params) = sub_sig {
        for sp in params {
            if !sp.name.is_empty() {
                names.insert(Symbol::intern(&sp.storage_name()));
            }
            collect_sub_signature_syms(&sp.sub_signature, names);
        }
    }
}

impl SubData {
    /// A routine with an empty signature and body, no captures and a fresh id:
    /// the base that a literal fills in with `..SubData::empty(package, name)`.
    // Cost: O(1).
    pub fn empty(package: Symbol, name: Symbol) -> Self {
        SubData {
            fixtures: None,
            package,
            name,
            params: empty_params(),
            param_defs: empty_param_defs(),
            body: std::sync::Arc::new(Vec::new()),
            is_rw: false,
            is_raw: false,
            env: Env::new(),
            assumed_positional: Vec::new(),
            assumed_named: ValueMap::default(),
            id: next_instance_id(),
            is_direct_code: false,
            is_rebuilt: false,
            loop_label: None,
            empty_sig: false,
            is_bare_block: false,
            compiled_code: None,
            compiled_fns: None,
            compiled_routine: None,
            is_decl_expr_thunk: false,
            source_line: None,
            source_file: None,
            owned_captures: Vec::new(),
            authoritative_captures: Vec::new(),
            own_cell_captures: Vec::new(),
            upvalues: Vec::new(),
            captured_fatal_mode: false,
            param_name_syms_cache: std::sync::OnceLock::new(),
            _state_scope_guard: None,
            captured_readonly: None,
            routine_cell: Default::default(),
            routine_ctx: Default::default(),
        }
    }

    /// Whether `Code.ACCEPTS` calls this code with the topic: rakudo's
    /// `self.count ?? self($topic) !! self()`. A signature without a
    /// positional (`-> { }`, `-> :$a { }`) has a count of 0.
    // Cost: O(p), p = parameters.
    pub fn takes_topic(&self) -> bool {
        !self.empty_sig
            && (self.param_defs.is_empty()
                || self.param_defs.iter().any(|p| {
                    !p.named
                        && !(p.slurpy && (p.name.starts_with('%') || p.name.starts_with("**%")))
                }))
    }

    /// How a WhateverCode renders in `.raku` / `.gist`: the source it was
    /// written as (`*.not`, `* + 1`), or `WhateverCode.new` when the parser
    /// did not record it. `None` when this is not a WhateverCode.
    // Cost: O(1) (two env probes) plus the length of the text.
    pub fn whatever_code_repr(&self) -> Option<String> {
        let is_wc = matches!(
            self.env.get_sym(crate::symbol::well_known::callable_type()).map(Value::view),
            Some(ValueView::Str(kind)) if kind.as_str() == "WhateverCode"
        );
        if !is_wc {
            return None;
        }
        Some(
            match self
                .env
                .get_sym(crate::symbol::wk::whatever_source())
                .map(Value::view)
            {
                Some(ValueView::Str(text)) => text.to_string(),
                // A closure keeps its source on its compiled body.
                _ => match self
                    .compiled_code
                    .as_ref()
                    .and_then(|cc| cc.whatever_source.as_deref())
                {
                    Some(text) => text.to_string(),
                    None => "WhateverCode.new".to_string(),
                },
            },
        )
    }

    /// The storage key of the entry `p` of [`Self::params`]: a sigilless
    /// parameter is spelled bare there but binds its term key (ADR-12441).
    // Cost: O(d), d = param_defs.
    pub fn param_storage_sym(&self, p: &str) -> Symbol {
        // A block's `-> $self` is the user lexical, not the `self` term.
        if p == "self" {
            crate::symbol::wk::lex_self()
        } else if self
            .param_defs
            .iter()
            .any(|pd| pd.sigilless && pd.name == p)
            && !self
                .param_defs
                .iter()
                .any(|pd| !pd.sigilless && pd.name == p)
        {
            Symbol::intern(&crate::term_names::term_key(p))
        } else {
            Symbol::intern(p)
        }
    }

    /// This code object's [`ParamNameSyms`], built on first use and shared
    /// thereafter.
    pub fn param_name_syms(&self) -> &Arc<ParamNameSyms> {
        self.param_name_syms_cache.get_or_init(|| {
            let params: Vec<Symbol> = self
                .params
                .iter()
                .map(|p| self.param_storage_sym(p))
                .collect();
            let mut call_local: rustc_hash::FxHashSet<Symbol> = params.iter().copied().collect();
            for param in self.params.iter() {
                if let Some(bare) = param.strip_prefix('^') {
                    // Placeholder parameters publish a twigil-less alias in
                    // the environment (`$^a` also binds `$a`).  That alias is
                    // still call-local: the closure writeback must not treat
                    // it as a mutation of a same-named lexical in its caller.
                    call_local.insert(Symbol::intern(bare));
                } else if let Some(bare) = param.strip_prefix("&^") {
                    call_local.insert(Symbol::intern(&format!("&{bare}")));
                }
            }
            let param_def_syms: Vec<Symbol> = self
                .param_defs
                .iter()
                .map(|pd| Symbol::intern(&pd.storage_name()))
                .collect();
            for (pd, &name_sym) in self.param_defs.iter().zip(&param_def_syms) {
                if !pd.name.is_empty() {
                    call_local.insert(name_sym);
                    // The parameter's own type-constraint metadata is
                    // call-local too: it must not be written back over a
                    // same-named typed lexical in the caller (#9965).
                    call_local.insert(crate::meta_ns::MetaNs::Type.key(name_sym));
                    if let Some(bare) = pd.name.strip_prefix('^') {
                        call_local.insert(Symbol::intern(bare));
                    } else if let Some(bare) = pd.name.strip_prefix("&^") {
                        call_local.insert(Symbol::intern(&format!("&{bare}")));
                    }
                }
                collect_sub_signature_syms(&pd.sub_signature, &mut call_local);
            }
            let light_bindable = !self.params.is_empty()
                && self.param_defs.is_empty()
                && self.params.iter().all(|p| is_light_bindable_param_name(p));
            // A closure with no parameters at all (`-> { 1 }`, `sub () { 1 }`)
            // binds nothing: an empty signature the light paths serve at
            // exact arity 0. A call with arguments still declines (the arity
            // test) and the general binder reports it.
            let light_def_params = if self.params.is_empty() && self.param_defs.is_empty() {
                Some(Vec::new().into_boxed_slice())
            } else {
                crate::param_bind_shape::light_def_params(&self.param_defs)
            };
            let light_call_params =
                crate::param_bind_shape::light_call_params(&self.params, &self.param_defs);
            let light_fill_params = crate::param_fill_shape::light_fill_params(&self.param_defs);
            let light_parts_params = crate::param_parts_shape::light_parts_params(&self.param_defs);
            let light_slurpy_params =
                crate::param_slurpy_shape::light_slurpy_params(&self.param_defs);
            let entry_params = crate::closure_entry_params::entry_params(&self.param_defs);
            let light_call_legacy = if light_bindable {
                None
            } else if self.param_defs.is_empty()
                && matches!(self.params.as_slice(), [p] if p == "_")
            {
                Some(LightCallLegacy::Topic)
            } else if self.param_defs.len() == self.params.len()
                && self
                    .param_defs
                    .iter()
                    .zip(self.params.iter())
                    .all(|(pd, p)| pd.name == *p)
                && crate::param_bind_shape::placeholder_defs_are_plain(&self.param_defs)
            {
                Some(LightCallLegacy::Placeholders)
            } else {
                None
            };
            Arc::new(ParamNameSyms {
                params,
                param_defs: param_def_syms,
                call_local,
                light_bindable,
                light_def_params,
                light_call_params,
                light_fill_params,
                light_parts_params,
                light_slurpy_params,
                entry_params,
                light_call_legacy,
            })
        })
    }

    /// Whether this is a routine or a block, as its signature's untyped
    /// parameters tell (`Any` or `Mu`).
    // Cost: O(1).
    pub fn signature_home(&self) -> signature::SigHome {
        // The block made of a `where` clause shows its topic's `Mu`.
        if self.name.as_str() == signature_where::CONSTRAINT_BLOCK {
            return signature::SigHome::Routine;
        }
        if self.is_bare_block || self.compiled_code.as_ref().is_some_and(|cc| !cc.is_routine) {
            signature::SigHome::Block
        } else {
            signature::SigHome::Routine
        }
    }

    /// Whether calling this code object hands its return value back as a
    /// **container** rather than decontainerizing it — i.e. whether a `Proxy`
    /// it produced must reach the caller un-FETCHed.
    ///
    /// Only a plain `sub`/`method` decontainerizes. Three things put a code
    /// object outside that class:
    ///
    /// - it is declared `is raw` or `is rw` (the rule
    ///   [`crate::opcode::CompiledFunction::returns_container`] states for a
    ///   compiled routine);
    /// - it is not a `Routine` at all — a bare block (`{ ... }`) and a pointy
    ///   block (`-> { ... }`) return raw;
    /// - it is a routine whose traits this code object no longer carries. An
    ///   anonymous `sub` is built from an `Expr::AnonSubParams`, and that AST
    ///   variant records `is_rw` but has no field for `is_raw`, so
    ///   `sub () is raw { Proxy.new(...) }` is indistinguishable here from a
    ///   plain one. "Unknown" therefore answers *container*, which is what
    ///   every shape but `is rw` already did before #7748; a declared routine
    ///   (which does carry its own `CompiledFunction`) is answered exactly.
    pub fn returns_container(&self) -> bool {
        if self.is_raw || self.is_rw {
            return true;
        }
        if self.is_bare_block || self.compiled_code.as_ref().is_some_and(|cc| !cc.is_routine) {
            return true;
        }
        self.compiled_routine
            .as_ref()
            .is_none_or(|cf| cf.returns_container())
    }

    /// Whether the caller FETCHes a `Proxy` this code object returns: not when
    /// it [returns a container](Self::returns_container), nor when its
    /// compiled routine is a 6.c one
    /// ([`crate::opcode::CompiledFunction::keeps_returned_proxy`], #21684).
    // Cost: O(1).
    pub fn fetches_returned_proxy(&self) -> bool {
        !self.returns_container()
            && !self
                .compiled_routine
                .as_ref()
                .is_some_and(|cf| cf.keeps_returned_proxy)
    }

    /// [`Self::returns_container`] for a multi candidate: a compiled routine
    /// answers exactly; one with no compiled body (the forwarding sub an
    /// `is export` method installs) answers from its own declaration instead
    /// of the "unknown means container" default, which made every call of
    /// such a dispatcher look container-returning (#15094).
    //
    // A method's callable (a `Method` object's candidate, as a primed
    // `.assuming` dispatcher lists them) is a routine whose body is compiled as
    // a method, not as a `Routine` body: the block shapes below would call it
    // container-returning, which it is not. Its own `is rw` / `is raw` / `return-rw` decide.
    // Cost: O(1) for a compiled routine or a declared-rw / raw method; otherwise
    // as [`Self::declares_container_return`] (a method: O(b), b = body AST nodes).
    pub fn candidate_returns_container(&self) -> bool {
        if self.routine_cell.method_owner().is_some() {
            return self.is_raw || self.is_rw || crate::opcode::body_uses_return_rw(&self.body);
        }
        if self.compiled_routine.is_some() {
            self.returns_container()
        } else {
            self.declares_container_return()
        }
    }

    /// The strict twin of [`Self::returns_container`]: whether this code
    /// object's *own declaration* says it hands back a container, answering
    /// "decontainerizes" for a routine whose traits are unknown instead of
    /// "container".
    ///
    /// For a gate that *grants* a container (a wrapped accessor asked for its
    /// attribute's Scalar through the wrapper chain), over-approximating would
    /// make a plain `method ($s: |c) { callsame }` wrapper assignable, which
    /// raku refuses. An anonymous routine carries its `is rw` / `is raw`
    /// traits here, and an explicit `return-rw` is read off the body.
    // Cost: O(1) for a declared-rw / raw routine or a block; otherwise O(b),
    // b = body AST nodes (the `return-rw` scan).
    pub fn declares_container_return(&self) -> bool {
        self.is_raw
            || self.is_rw
            || self.is_bare_block
            || self.compiled_code.as_ref().is_some_and(|cc| !cc.is_routine)
            || self
                .compiled_routine
                .as_ref()
                .is_some_and(|cf| cf.returns_container())
            || crate::opcode::body_uses_return_rw(&self.body)
    }
}

fn gcd(mut a: i64, mut b: i64) -> i64 {
    a = a.wrapping_abs();
    b = b.wrapping_abs();
    while b != 0 {
        let t = b;
        b = a % b;
        a = t;
    }
    a
}

/// A `Rat` whose parts are already in lowest terms with a positive
/// denominator (the caller's arithmetic proved it, e.g.
/// `builtins::arith::rat::reduced_rat_op`): [`make_rat`] without its gcd.
// Cost: O(1).
pub fn make_reduced_rat(num: i64, den: i64) -> Value {
    debug_assert!(
        den > 0 && gcd(num, den) == 1,
        "make_reduced_rat({num}, {den})"
    );
    Value::Rat(num, den)
}

pub fn make_rat(num: i64, den: i64) -> Value {
    // `-(-2**63)` does not fit in 64 bits.
    if num == i64::MIN || den == i64::MIN {
        return make_big_rat(NumBigInt::from(num), NumBigInt::from(den));
    }
    let (n, d) = crate::ast::literal::normalize_rat(num, den);
    Value::Rat(n, d)
}

/// Create a Rat from BigInt numerator/denominator.
/// Per Raku spec, Rat denominators are limited to uint64 range.
/// When the reduced denominator exceeds this, degrade to Num.
/// Use `make_big_fat_rat` for FatRat contexts that should never degrade.
pub fn make_big_rat(num: NumBigInt, den: NumBigInt) -> Value {
    if den.is_zero() {
        if num.is_zero() {
            return Value::Rat(0, 0);
        }
        return if num.is_positive() {
            Value::Rat(1, 0)
        } else {
            Value::Rat(-1, 0)
        };
    }
    let g = big_gcd::big_gcd(&num, &den);
    let mut n = num / &g;
    let mut d = den / &g;
    if d.is_negative() {
        n = -n;
        d = -d;
    }
    if let (Some(n_i64), Some(d_i64)) = (n.to_i64(), d.to_i64()) {
        Value::Rat(n_i64, d_i64)
    } else {
        Value::bigrat(n, d)
    }
}

thread_local! {
    // Mirrors `$*RAT-OVERFLOW`'s effective value for the arithmetic op
    // currently executing, so `make_big_rat_arith` (a pure value-level
    // function with no `Interpreter` access, called from a dozen sites
    // across `src/builtins/arith/`) can honor it without threading an
    // interpreter reference through every one of those call sites. Set only
    // around the VM's own binary-op opcode handlers
    // (`Interpreter::rat_overflow_scope_for`, `src/vm/vm_arith_ops.rs`),
    // which already resolve `$*RAT-OVERFLOW` per the caller's actual dynamic
    // scope before entering the arithmetic primitive -- so this is a scoped
    // relay of a value already correctly resolved, not an approximation of
    // it. Defaults to `false` (the historical degrade-to-`Num` behavior) for
    // every other caller (`nqp::` ops, `[+]`-style reduction, atomic
    // increment, ...), which do not yet consult `$*RAT-OVERFLOW`.
    static RAT_OVERFLOW_PREFERS_FATRAT: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// RAII guard that restores the previous [`RAT_OVERFLOW_PREFERS_FATRAT`] value
/// on drop, so an early return from the guarded call still cleans up.
pub struct RatOverflowScope(bool);

impl RatOverflowScope {
    pub fn set(prefers_fatrat: bool) -> Self {
        let prev = RAT_OVERFLOW_PREFERS_FATRAT.with(|c| c.replace(prefers_fatrat));
        RatOverflowScope(prev)
    }
}

impl Drop for RatOverflowScope {
    fn drop(&mut self) {
        RAT_OVERFLOW_PREFERS_FATRAT.with(|c| c.set(self.0));
    }
}

/// Create a Rat from BigInt numerator/denominator, used for arithmetic results.
/// Per Raku spec, Rat denominators are limited to uint64 range after reduction.
/// When the reduced denominator exceeds this, degrade to Num -- unless the
/// current scope's `$*RAT-OVERFLOW` prefers `FatRat` (see
/// [`RAT_OVERFLOW_PREFERS_FATRAT`]), in which case upgrade instead.
/// This is different from `make_big_rat` which preserves BigRat for literal values.
pub fn make_big_rat_arith(num: NumBigInt, den: NumBigInt) -> Value {
    if den.is_zero() {
        if num.is_zero() {
            return Value::Rat(0, 0);
        }
        return if num.is_positive() {
            Value::Rat(1, 0)
        } else {
            Value::Rat(-1, 0)
        };
    }
    let g = big_gcd::big_gcd(&num, &den);
    let mut n = num / &g;
    let mut d = den / &g;
    if d.is_negative() {
        n = -n;
        d = -d;
    }
    make_big_rat_arith_reduced(n, d)
}

/// [`make_big_rat_arith`] for a fraction already in lowest terms with a
/// positive denominator (as `big_rat_ops::reduced_big_rat_op` answers).
// Cost: O(n) for the range checks, n = words of the parts.
pub fn make_big_rat_arith_reduced(n: NumBigInt, d: NumBigInt) -> Value {
    if let (Some(n_i64), Some(d_i64)) = (n.to_i64(), d.to_i64()) {
        Value::Rat(n_i64, d_i64)
    } else if d.to_u64().is_none() || d.bits() > 64 {
        // Per Raku spec, Rat denominators are limited to uint64 range.
        // When arithmetic produces a denominator exceeding this, degrade to
        // Num -- or, when `$*RAT-OVERFLOW = FatRat` is in effect, upgrade to
        // FatRat instead (`$*RAT-OVERFLOW`'s documented behavior).
        // The bits() check is a redundant safety net for d.to_u64().
        if RAT_OVERFLOW_PREFERS_FATRAT.with(|c| c.get()) {
            Value::bigfatrat(n, d)
        } else {
            Value::Num(bigrat_to_f64(&n, &d))
        }
    } else {
        Value::bigrat(n, d)
    }
}

/// Create a FatRat from BigInt numerator/denominator.
/// Unlike `make_big_rat`, this never degrades to Num — FatRat has unlimited precision.
pub fn make_big_fat_rat(num: NumBigInt, den: NumBigInt) -> Value {
    if den.is_zero() {
        if num.is_zero() {
            return Value::Rat(0, 0);
        }
        return if num.is_positive() {
            Value::Rat(1, 0)
        } else {
            Value::Rat(-1, 0)
        };
    }
    let g = big_gcd::big_gcd(&num, &den);
    let mut n = num / &g;
    let mut d = den / &g;
    if d.is_negative() {
        n = -n;
        d = -d;
    }
    make_big_fat_rat_reduced(n, d)
}

/// [`make_big_fat_rat`] for a fraction already in lowest terms with a
/// positive denominator (as `big_rat_ops::reduced_big_rat_op` answers).
// Cost: O(1) beyond the i64 range checks.
pub fn make_big_fat_rat_reduced(n: NumBigInt, d: NumBigInt) -> Value {
    if let (Some(n_i64), Some(d_i64)) = (n.to_i64(), d.to_i64()) {
        // A FatRat that reduces into i64 range stays a FatRat (its identity is
        // not lost just because the current value is small).
        Value::FatRat(n_i64, d_i64)
    } else {
        Value::bigfatrat(n, d)
    }
}

pub use mutsu_syntax::rational_float::{bigrat_to_f64, rat_to_f64};

/// Distinguishes the array/list container kinds.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub enum ArrayKind {
    /// `(1,2,3)` — flattens in slurpy context, `.raku` → `(1, 2, 3)`
    List,
    /// `[1,2,3]` — doesn't flatten, `.raku` → `[1, 2, 3]`
    Array,
    /// `$(1,2,3)` — Scalar-wrapped list, doesn't flatten, `.raku` → `$(1, 2, 3)`
    ItemList,
    /// `$[1,2,3]` — Scalar-wrapped array, doesn't flatten, `.raku` → `$[1, 2, 3]`
    ItemArray,
    /// `my @a[2;3]` — shaped (multidimensional) array declared with fixed dimensions
    Shaped,
    /// `my $x = @a` of a shaped `@a` — the Scalar-wrapped shaped array
    ItemShaped,
    /// Lazy array — backed by an infinite range or similar lazy source.
    /// Operations like `pop`, `push`, `elems` should throw `X::Cannot::Lazy`.
    Lazy,
}

/// Backing storage for `Value::Hash`. Bundles the key/value map with its
/// container type metadata (element/key types) and object-hash original keys,
/// so the metadata travels WITH the hash through copy-on-write and rebuilds —
/// replacing the fragile `Arc::as_ptr`-keyed side tables (the root of the
/// intermittent typed-hash / object-hash flaky). `Deref`s to the inner map so
/// the overwhelming majority of read sites (`.get`/`.iter`/`.len`/`.values`/…)
/// are unchanged; only structural mutation/rebuild sites touch the wrapper.
#[derive(Debug, Clone, Default)]
pub struct HashData {
    /// The key/value map. [`ValueMap`], not a std `HashMap`: the keys are
    /// runtime data, so the hasher is a randomly-seeded fast one rather than
    /// SipHash (ADR-0103 / #8333).
    pub map: ValueMap,
    /// This hash's `.WHICH` identity. Lazily minted and never reused, so two
    /// dead temporaries cannot collide the way their recycled ADDRESSES could
    /// (`{a=>1}.WHICH eq {a=>1}.WHICH` was `True`). See [`which_id::WhichId`].
    pub which_id: which_id::WhichId,
    /// Element value-type constraint (e.g. `Int` for `my Int %h`), if any.
    pub value_type: Option<String>,
    /// Object-hash key-type constraint (e.g. `Mu` for `my %h{Mu}`), if any.
    /// `Some(..)` marks this as an object hash (`.WHICH`-keyed).
    pub key_type: Option<String>,
    /// Declared container type name (e.g. `Map`, `Hash[Int]`, `array[int]`) —
    /// mirrors `ContainerTypeInfo::declared_type`. Distinguishes an immutable
    /// `Map` from a plain `Hash`, etc.
    pub declared_type: Option<String>,
    /// For object hashes / typed-key hashes: maps each stored `.WHICH` key
    /// string back to the original key object (so `.keys`/subscript see the
    /// real key, not the WHICH string).
    pub original_keys: Option<ValueMap>,
    /// `is default(...)` element default — the value a missing-key read yields.
    /// Embedded (replacing the former `Arc::as_ptr`-keyed `hash_defaults` side
    /// table) so it travels with the hash through copy-on-write — the pointer
    /// table broke whenever the backing `Arc` was rebuilt. Mirrors the array
    /// `ArrayData::default` field.
    pub default: Option<Box<Value>>,
    /// Rakudo container-descriptor name override for `.VAR.name`. `Some` only
    /// on the fresh anonymous container an unsupplied `%`-param binds
    /// ("element"), so `%o.VAR.name` distinguishes it from a supplied one
    /// (Text::CSV's `@kh.VAR.name ne "element"` guard). `None` keeps the
    /// reflector's syntactic-name fallback. Mirrors
    /// `ArrayData::descriptor_name`.
    pub descriptor_name: Option<Box<str>>,
    /// ADR-0040: `true` when this hash's values are NOT element containers.
    ///
    /// mutsu represents several associative things that are not a Raku `Hash`
    /// with this same repr, and raku says their values are bare: a `Map`, a
    /// `Match`'s capture map, a slurpy `*%h`/`%_`, a `Capture`'s `.hash`. An
    /// `Array` carries the same distinction in its `ArrayKind` tag (`List` vs
    /// `Array`); a hash has no such tag, so it lives here.
    ///
    /// Set by [`crate::value::Value::hash_bare_values`] and read by
    /// `Value::elements_are_containers` (which is what `.VAR` answers from) and
    /// by `Value::hash`, which must not itemize the values of a hash that has
    /// declared they are not containers.
    pub bare_values: bool,
    /// `true` once `nqp::atkey` has promoted every value of this hash to its
    /// element cell, the Scalar containers Rakudo's `$!storage` holds (#15106).
    /// From then on a bare value in the map is one `nqp::bindkey` bound on
    /// purpose, and `atkey` answers it as it is.
    pub storage_cells: bool,
    /// A pseudo-stash (`declared_type` `PseudoStash`) built by 6.e code: its
    /// class is `CORE::v6e::PseudoStash`, whose read of a symbol it does not
    /// hold is an `X::NoSuchSymbol` Failure rather than 6.c's `Nil`.
    pub pseudo_stash_6e: bool,
    /// The mutation version a published lock-free snapshot of this node is
    /// validated against (ADR-18637 S1, #19975); the `ArrayData` twin is its
    /// `snapshot_version`. A copy of the node starts unset.
    pub snapshot_version: snapshot_version::SnapshotVersion,
    /// The role composition `does` stored on this hash (ADR-20967); empty for
    /// a plain hash. Follows the node's identity: see [`node_composition`].
    pub composition: node_composition::NodeComposition,
}

/// The type object of 6.e's `PseudoStash` class, as `CORE::v6e::PseudoStash`
/// spells it. 6.c's (and so 6.d's) is the plain `PseudoStash`; a stash value
/// tells the two apart by [`HashData::pseudo_stash_6e`].
pub const V6E_PSEUDO_STASH: &str = "CORE::v6e::PseudoStash";

/// Backing data for `Value::Array`: the element vector plus embedded
/// container type metadata (mirrors `HashData`). `Deref`/`DerefMut` to
/// `Vec<Value>` keep the overwhelming majority of read sites
/// (`.iter`/`.len`/`.get`/indexing/…) unchanged; only structural
/// mutation/rebuild sites touch the wrapper. Embedding the metadata in the
/// container (instead of an `Arc`-pointer-keyed side table) means it travels
/// through copy-on-write and can never be inherited by an unrelated array
/// via pointer reuse.
#[derive(Debug, Default)]
pub struct ArrayData {
    items: Vec<Value>,
    /// Number of dead slots at the front of `items` left behind by
    /// [`ArrayData::shift_front`] (#9121). The live elements are
    /// `items[head..]`; the dead prefix holds `Value::NIL` so it keeps
    /// nothing alive. Always `0` while `native` is set, and reset to `0` by
    /// every mutable/owning accessor, so only the read-only chokepoint has to
    /// honour it. MoarVM's `VMArray` keeps the same start offset, which is
    /// what makes a front shift O(1) there.
    head: usize,
    /// This array's `.WHICH` identity — see the `HashData` twin and
    /// [`which_id::WhichId`].
    pub which_id: which_id::WhichId,
    /// Native numeric `array[T]` payload, when this array has been promoted
    /// to ADR-0015 P3b storage. `items` is then only the seed — the payload
    /// node and its lazily-filled decode cache live behind
    /// [`native_backing::NativeBacking`] (docs/adr/0030), refreshed by the
    /// accessor chokepoint.
    native: Option<Box<NativeBacking>>,
    /// Element value-type constraint (e.g. `Int` for `my Int @a`), if any.
    pub value_type: Option<String>,
    /// Key-type constraint — unused for arrays, present so the shared
    /// embed/tag machinery treats all containers uniformly.
    pub key_type: Option<String>,
    /// Declared container type name (e.g. `Array[Int]`, `array[int]`), if any.
    pub declared_type: Option<String>,
    /// `is default(...)` element default. Embedded so it travels with the
    /// container through copy-on-write (the pointer-keyed side table broke
    /// whenever the backing Arc was rebuilt), and so pure value-level code
    /// (e.g. the Array→Slip coercion materializing holes) can read it.
    pub default: Option<Box<Value>>,
    /// Dimensions of a shaped (multidimensional) array (`my @a[2;3]`). `Some`
    /// only on `ArrayKind::Shaped` arrays. Embedded (replacing the former
    /// `Arc::as_ptr`-keyed `ShapedArrayIds` side table) so the shape travels
    /// with the container through copy-on-write. A boxed slice, not a `Vec`:
    /// a shape is never grown in place, and the 8 bytes it saves pay for
    /// `nqp_elem` below (the `ArrayData` size is pinned in `which_id.rs`).
    pub shape: Option<Box<[usize]>>,
    /// Indices that were explicitly element-assigned (`@a[i] = …`), as opposed
    /// to autovivification gaps. `None` means the array was bulk/literal-
    /// constructed, so every in-range index exists (the historical
    /// "no side table → all exist" fallback). `Some(set)` means element-wise
    /// assignment has occurred: an in-range slot exists iff it is in the set OR
    /// its value is not a `Package("Any")` hole. Embedded (not an env-name-keyed
    /// side table) so it travels with the value across scopes, closures, and
    /// method calls — the former `__mutsu_initialized_index::name` table was
    /// scoped to the assigning frame and lost on scope exit, so an outer array
    /// filled from inside a method/closure (e.g. HTTP::Status's `method sink`
    /// populating `@codes`) reported every gap as existing.
    pub initialized: Option<rustc_hash::FxHashSet<usize>>,
    /// Rakudo container-descriptor name override for `.VAR.name`. `Some` only
    /// on the fresh anonymous container an unsupplied `@`-param binds
    /// ("element"), so `@kh.VAR.name` distinguishes it from a supplied one
    /// (Text::CSV's `@kh.VAR.name ne "element"` guard — its rakudo#2483
    /// workaround). `None` keeps the reflector's syntactic-name fallback.
    pub descriptor_name: Option<Box<str>>,
    /// The element kind an nqp VMArray was created with (#9235): an
    /// `nqp::list_i` / `list_n` / `list_s` is a native array whose growth
    /// slots are `0` / `0e0` / the null string, where an untyped `nqp::list`
    /// grows with null. Every other array is [`NqpElemKind::Object`].
    pub nqp_elem: NqpElemKind,
    /// This array is a `:=`-bound SLICE (`my @s := @a[1, 2]`, a sigilless
    /// `\t` bound to `@a[0;0;(0,1)]`): its elements are write-through
    /// `ContainerRef` cells into the source, so a whole-value assignment
    /// distributes through them at fixed arity instead of replacing them.
    /// Set by the bind on the bound value itself (ADR-0097: binding metadata
    /// lives on the binding's home, not under a name-keyed env marker), so it
    /// cannot outlive the binding or leak to a later same-named variable.
    /// "Elements are cells" alone is not the signal: `.grep`'s rw-topic
    /// promotion can leave cells in an unrelated array that must keep plain
    /// replace semantics.
    pub bound_slice: bool,
    /// This array is a row of a multi-dimensional shaped array (#19282):
    /// rakudo hands it out as an `Array::ShapedView` of the parent, which is
    /// what `.WHAT` and `.^name` report. Reads and writes go through the
    /// shared row node either way. A copy is a new array, never a view.
    pub row_view: bool,
    /// This `List` is the listing of a whole `BagHash` or `MixHash`, whose
    /// pairs write its weights ([`quanthash_weights`]).
    pub quanthash_listing: bool,
    /// The type a `$!reified` read of this node answers (ADR-12700 §3.2).
    /// It is a property of the storage, not of the wrapper: an `Array` bound
    /// with an `nqp::list` reads raw.
    pub reified: ReifiedKind,
    /// This node's elements are bare values, not Scalar containers: an
    /// `IterationBuffer` made by `nqp::create`, a List's storage, or an Array
    /// bound over such a buffer. An Array's own elements are Scalars in
    /// Rakudo, which a slot of its `$!reified` view reads as (`nqp::atpos`
    /// hands out the element's container); a bare node's slot reads as its
    /// value (#20121). Atomic so a read through a shared view can record it.
    pub bare_slots: std::sync::atomic::AtomicBool,
    /// The mutation version a published lock-free snapshot of this node is
    /// validated against (ADR-18637 S1). Unset until a cell first publishes
    /// a snapshot of this node; from then on every mutable access to the node
    /// bumps it (`Trace::note_mutable_access`). A copy of the node is a new
    /// container and starts unset.
    pub snapshot_version: std::sync::OnceLock<std::sync::Arc<std::sync::atomic::AtomicU64>>,
    /// The lazy source the elements after `items` still come from, rakudo's
    /// `$!todo` (ADR-19760). `None` for a fully reified array. `items` is the
    /// reified prefix; only the VM layer pulls more (`Interpreter::reify_array_to`),
    /// because pulling runs user code. A value-layer reader that needs the
    /// whole array treats a tail as rakudo treats a lazy array.
    pub lazy_tail: Option<Box<LazyTail>>,
    /// The role composition `does` stored on this array (ADR-20967); empty
    /// for a plain array. Follows the node's identity, as `which_id` does:
    /// see [`node_composition`].
    pub composition: node_composition::NodeComposition,
}

/// What a list's storage is in Rakudo (ADR-12700 §3.2), which
/// `nqp::getattr($list, List, '$!reified')` answers.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub enum ReifiedKind {
    /// An `IterationBuffer`: the storage of an Array and of a List built at
    /// run time (`List.new`, `.List`, a comma list that splices a Slip).
    #[default]
    IterationBuffer,
    /// A comma list's raw `VMArray` (Rakudo's `infix:<,>`): raw while the
    /// node is a List's storage; an Array the node ends up behind (`my @a =
    /// 1, 2`) reifies through an `IterationBuffer`.
    CommaList,
    /// A raw `VMArray` whatever holds it: an `nqp::list`, or a node a raw
    /// handle was bound into.
    VmArray,
}

/// See [`ArrayData::lazy_tail`].
#[derive(Debug, Clone)]
pub struct LazyTail {
    /// The source, a `Value::LazyList`: its own cache and generation state
    /// stay with it, so a sequence still extends from its true history after
    /// an element of the reified prefix was overwritten.
    pub source: Value,
    /// How many of the source's elements the array has taken into `items`.
    pub pulled: usize,
    /// The source ran out and every element is in `items`: the array is
    /// eager from then on (rakudo's `is-lazy` turns False), though a handle
    /// may still carry the `Lazy` kind it was given while the tail lived.
    pub done: bool,
    /// The `@` variable the array was stored into (`@s`), the name a
    /// reified element's type-check failure reports, as rakudo's container
    /// descriptor names it (#20160). `None` for an array no variable holds.
    pub name: Option<crate::symbol::Symbol>,
}

/// See [`ArrayData::nqp_elem`]. MoarVM keeps the same distinction as the
/// array's REPR slot type (`VMArray` of `obj` vs. `int64`/`num64`/`str`).
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub enum NqpElemKind {
    /// An object array (`nqp::list`) -- and every non-nqp array.
    #[default]
    Object,
    /// `nqp::list_i`.
    Int,
    /// `nqp::list_n`.
    Num,
    /// `nqp::list_s`.
    Str,
}

/// Value stored in an enum variant: an integer, a string, or an arbitrary Value.
#[derive(Debug, Clone, PartialEq, serde::Serialize, serde::Deserialize)]
pub enum EnumValue {
    Int(i64),
    Str(String),
    /// Arbitrary value (e.g., Array for typed enums like `my Array enum ...`)
    Generic(Box<Value>),
}

/// The public `Value` type: one NaN-boxed 8-byte word behind the newtype
/// **seal** (ADR-0005, 3b-1 step B — the representation flip). The field and
/// the `NanBox` encoding are private to `crate::value`; `ValueRepr`
/// survives as the transient *working* enum crossed through
/// `Value::into_repr` / `Value::from_repr`, and borrowed reads decode
/// through [`Value::view`]. Call sites outside `src/value/` see only the
/// 3b-0 wall API, which is unchanged by the flip.
#[derive(Clone)]
pub struct Value(nanbox::NanBox);

impl std::fmt::Debug for Value {
    /// Forward to the repr decode so debug output is byte-identical to the
    /// pre-flip derived output (trace logs and test expectations never see
    /// the packed word).
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.fmt(f)
    }
}

impl Value {
    /// Raw NaN-box word: the bit-identical inline payload, or the heap address
    /// for a pointer variant. Read-only, so exposing the bits does not breach
    /// the newtype seal's ownership rules (the word still owns its payload
    /// reference).
    ///
    /// Used by the JIT Tier B inline emitter (see `jit_words`) and, as a
    /// *stored* before-image, by [`AttrBits`] — which needs the bits themselves
    /// rather than [`Self::same_binding`]'s pairwise compare, because it keeps
    /// them after the values it read are gone.
    #[inline]
    pub fn nanbox_bits(&self) -> u64 {
        self.0.bits()
    }

    /// Whether this value is a word with no pointer payload: a small `Int`, a
    /// `Num`, `Nil`, `Whatever`, `HyperWhatever`, a `Bool` or a type object.
    /// Such a value has no `sink` of its own, is never a `Failure`, `Proxy`,
    /// `Seq` or `Proc`, and so sinks to nothing. A pure tag probe.
    // Cost: O(1).
    #[inline]
    pub fn is_payload_free_word(&self) -> bool {
        nanbox::word_is_refcount_free(self.0.bits())
    }

    /// O(1) *binding* identity: the same immediate value, or the same heap
    /// allocation. Unlike `PartialEq` it never walks container contents, so it is
    /// usable on hot paths that only need to know whether a name was **rebound**
    /// (as opposed to its container being mutated in place, which leaves the
    /// binding — and these bits — unchanged).
    #[inline]
    pub fn same_binding(&self, other: &Value) -> bool {
        self.nanbox_bits() == other.nanbox_bits()
    }
}

/// The payload shared by all holders of a Pair. Pair attributes are mutable
/// through `nqp::bindattr`, so the key/value cells need identity semantics
/// rather than the copy-on-write behavior of an Arc wrapper.
#[derive(Debug)]
pub enum PairKey {
    String(String),
    Value(Value),
    /// A string key sharing the flat body (`StrBody::Flat`, nothing else) of
    /// the `Str` it was built from: a named argument's key is a constant of
    /// its call site, so the Pair holds a reference instead of a copy
    /// (`Value::pair_str_key`, #19384).
    Shared(Arc<StrBody>),
}

#[derive(Debug)]
pub struct PairData {
    pub key: PairKey,
    pub value: Value,
    /// The container of the mutable QuantHash a `.pairs` Pair writes its
    /// weight into (a `ContainerRef` holding the BagHash/MixHash/SetHash),
    /// `None` for every other Pair (ADR-19693 stage 5).
    pub source: Option<Value>,
    /// The Pair object's own identity, for the `.WHICH` of a Pair that holds
    /// a container (whose identity is the object, not its content). See
    /// [`which_id::WhichId`].
    pub which_id: which_id::WhichId,
}

/// The `Value` representation (3b-1 step A). Private to `crate::value` — this
/// is the compile-time seal: only the wall API (`view()` / `as_*` /
/// constructors) crosses the module boundary. Tuple/unit variant construction
/// inside `src/value/` goes through the variant-named constructor shims on
/// `Value` below (which 3b-1 step B will turn into the NaN-box tag-packing
/// constructors); struct-like variants and all patterns use
/// `Value::from_repr(ValueRepr::...)` / `.0` directly.
#[allow(private_interfaces)]
#[derive(Debug, Clone)]
pub(in crate::value) enum ValueRepr {
    Int(i64),
    BigInt(Arc<NumBigInt>),
    Num(f64),
    Str(Arc<StrBody>),
    Bool(bool),
    Range(i64, i64),
    RangeExcl(i64, i64),
    RangeExclStart(i64, i64),
    RangeExclBoth(i64, i64),
    GenericRange {
        start: Arc<Value>,
        end: Arc<Value>,
        /// [`Value::range_written_ends`].
        written: Option<Box<(Value, Value)>>,
        excl_start: bool,
        excl_end: bool,
    },
    /// Distinguishes Array, List, and their itemized (Scalar-wrapped) variants.
    /// GC-migrated (§11 step 5c first wave): backed by a cycle-collectable
    /// `Gc<ArrayData>` rather than a plain `crate::gc::Gc<ArrayData>`.
    Array(crate::gc::Gc<ArrayData>, ArrayKind),
    /// The element storage of a `Buf`/`Blob` (ADR-0015 P2). Never a Raku-level
    /// value on its own: it lives in the buffer instance's attribute cell and
    /// only [`crate::value::value_buf`] constructs or reads it.
    BufStorage(crate::gc::Gc<BufData>),
    /// A raw nqp `VMArray` (ADR-12666): the element storage an `Array`/`List`
    /// would hold, held by the raw VM object instead of a high-level wrapper.
    /// Views as `ValueView::Array(_, ArrayKind::List)`.
    VmArray(crate::gc::Gc<ArrayData>),
    /// A raw nqp `VMHash` (ADR-12666). Views as `ValueView::Hash`.
    VmHash(Gc<HashData>),
    /// An `IterationBuffer` over an `Array`'s storage (ADR-12666 §3.6). Views
    /// as `ValueView::Array(_, ArrayKind::List)`.
    VmIterBuf(crate::gc::Gc<ArrayData>),
    /// The `bool` is the per-holder itemization flag (`true` when this hash sits
    /// in a `$` scalar container: `$(%h)` / `.item` / `my $h = %x`). It mirrors
    /// `ArrayKind::ItemArray` for arrays — a Value-level marker that shares the
    /// SAME `HashData` `Gc` as the non-itemized holder (so `=`-shared mutation
    /// still tracks), while `.raku` and list-context flattening read it to
    /// distinguish `${...}` / opaque-single-element from the bare `{...}` /
    /// spilled-pairs forms. Value equality/eqv IGNORE it (see `value_eq`).
    Hash(Gc<HashData>, bool),
    Rat(i64, i64),
    FatRat(i64, i64),
    /// A rational whose numerator or denominator overflows i64, stored as
    /// big integers. The `bool` is the FatRat flag: `true` when this is a
    /// (raku) `FatRat` (unlimited precision, full `.Str` expansion,
    /// `FatRat.new(..)` `.raku`), `false` for a plain big `Rat` (rounded
    /// `.Str` digit budget). Both flavours share this one variant because
    /// they must behave identically for arithmetic and value equality — only
    /// display, `.^name`, `.raku`, `.WHICH`, and eqv consult the flag. Read
    /// it via `Value::is_bigfatrat()`.
    BigRat(Box<NumBigInt>, Box<NumBigInt>, bool),
    Complex(f64, f64),
    /// Set (immutable) or SetHash (mutable). The bool is `true` for mutable (SetHash).
    Set(crate::gc::Gc<SetData>, bool),
    /// Bag (immutable) or BagHash (mutable). The bool is `true` for mutable (BagHash).
    Bag(crate::gc::Gc<BagData>, bool),
    /// Mix (immutable) or MixHash (mutable). The bool is `true` for mutable (MixHash).
    Mix(crate::gc::Gc<MixData>, bool),
    Package(Symbol),
    Routine {
        package: Symbol,
        name: Symbol,
        is_regex: bool,
        /// A direct pointer to the regex value (embedding its own
        /// closure-captured lexical scope, #8662) that a `&NAME` reference to
        /// a `my token`/`rule` resolved to AT THE MOMENT the reference was
        /// created — set only by `Value::routine_token_capture`. Bypasses the
        /// name-keyed `token_defs` registry lookup that match dispatch would
        /// otherwise redo at match time, which resolves to whatever is
        /// CURRENTLY registered under that short name rather than the
        /// specific declaration this reference was bound to: two objects
        /// each declaring `my token FULLRE {...}` under the same class
        /// register under the same registry key, so the second declaration's
        /// registration silently overwrote the first's, and a `&FULLRE`
        /// reference captured by the first object resolved, at match time,
        /// to the second object's token (#8680). `None` for every other
        /// `Routine` value (builtin/multi/method references, and a
        /// proto/multi token name, which must still resolve by LTM at match
        /// time and so has no single identity to capture).
        captured_regex: Option<Arc<Value>>,
    },
    /// The named-argument-flavour Pair (ADR-0021): a transient marker that
    /// only a call-site (a bareword-keyed fat-arrow/colonpair written
    /// directly in an argument list) may mint. No value-producing operation
    /// — a literal outside an argument list, a constructor, `.pairs`,
    /// iteration, coercion — may return one; see `ValuePair` below for that.
    Pair(crate::gc::Gc<PairData>),
    /// The positional (data) flavour of Pair — the default for everything
    /// that isn't call-site argument syntax, including a plain string key
    /// (not just a non-string typed key, despite the name predating
    /// ADR-0021's minting-default flip; preserves the original key type/
    /// value for `.key`/`.value`).
    ValuePair(crate::gc::Gc<PairData>),
    Enum {
        enum_type: Symbol,
        key: Symbol,
        value: EnumValue,
        index: usize,
    },
    Regex(Arc<String>),
    /// A regex literal carrying adverbs. Boxed payload to keep `Value` small
    /// (this variant has 13 fields).
    RegexWithAdverbs(Box<RegexAdverbs>),
    /// A *code-bearing* regex literal that closed over its defining scope: the
    /// pattern plus the lexicals its embedded `{ … }` / `<?{ … }>` / `:my`
    /// code refers to, snapshotted where the literal was evaluated.
    ///
    /// Deliberately views as [`ValueView::Regex`] — every existing regex
    /// consumer sees a plain pattern and needs no change; only the match
    /// entry points probe the repr (via [`Value::regex_closure_scope`]) to
    /// install the captured scope for the duration of the match.
    RegexCaptured(Arc<RegexClosure>),
    Sub(crate::gc::Gc<SubData>),
    /// A weak reference to a Sub (used for &?BLOCK self-references to break cycles).
    /// Upgrade to the strong value when accessed; returns Nil if expired.
    WeakSub(crate::gc::WeakGc<SubData>),
    Instance {
        class_name: Symbol,
        attributes: crate::gc::Gc<InstanceAttrs>,
        id: u64,
    },
    /// A lazily materialized regex `Match` (ADR-0016 P5). Presents as an
    /// `Instance("Match")` through `view()`, which forces the memoized
    /// one-level materialization — see [`match_lazy`].
    Match(crate::gc::Gc<MatchNode>),
    Junction {
        kind: JunctionKind,
        values: Arc<Vec<Value>>,
    },
    /// `Arc<SeqBody>`, not a bare element `Arc<Vec<Value>>` — the reification
    /// and consumption state (`SeqSource`) live in the body itself (ADR-0034),
    /// so every alias of one `Seq` observes a `.cache` (or any other
    /// non-consuming touch) that reifies it. `SeqBody: Deref<Target =
    /// Vec<Value>>` keeps every existing element-read call site unchanged.
    Seq(Arc<SeqBody>),
    /// HyperSeq: result of `.hyper` — order-preserving parallel map/grep
    /// (worker threads, see `vm_hyper_race_parallel.rs`).
    HyperSeq(Arc<SeqBody>),
    /// RaceSeq: result of `.race` — unordered parallel map/grep (worker threads).
    RaceSeq(Arc<SeqBody>),
    /// The `bool` is the per-holder `$`-itemization flag, exactly as
    /// `Hash`'s second field is: `my $x = slip(5, 6)` records the scalar
    /// container on the VALUE (`$x.raku` is `$(slip(5, 6))`) while a bare
    /// `slip(5, 6)` renders without it. It shares the SAME element `Arc`, and
    /// `ValueView::Slip` hides it, so every consumer that pattern-matches a
    /// `Slip` keeps flattening it — the flag is observed only by `.raku`.
    Slip(Arc<Vec<Value>>, bool),
    /// A `Slip` over a shared `ArrayData` node (ADR-17658): the elements are
    /// the node's live elements, so an edit of the node shows through. The
    /// `bool` is the `$`-itemization flag, as for [`ValueRepr::Slip`].
    SlipShared(crate::gc::Gc<SlipNode>, bool),
    LazyList(crate::gc::Gc<LazyList>),
    Version {
        parts: Vec<VersionPart>,
        plus: bool,
        minus: bool,
        /// The source spelling of the parts, joined by `.`, when it differs
        /// from what `parts` alone render to — Rakudo keeps `v1.02.3` as
        /// `"1.02.3"` while `.parts` still reports `(1, 2, 3)`. `None` for the
        /// common case where the parts round-trip exactly. Excludes the
        /// `+`/`-` suffix, which `plus`/`minus` carry.
        text: Option<Box<str>>,
    },
    Promise(SharedPromise),
    Channel(SharedChannel),
    Nil,
    Whatever,
    HyperWhatever,
    /// A value with mixin overrides from the `but` operator.
    /// Inner value is the original; the map maps type names (e.g. "Bool") to
    /// override values.
    ///
    /// The overrides map is a **GC node** (`Gc`, not `Arc`): `$type.^set_name`
    /// mutates it in place so the new name is visible through every alias of
    /// the mixed-in object, and only a `Gc` payload — which lives in the
    /// `GcBox`'s `UnsafeCell` — can hand out that aliased `&mut` with valid
    /// provenance (ADR-0013). It also makes the map a real collector node, so
    /// a cycle routed through mixin overrides is traced rather than treated as
    /// conservatively-rooted.
    Mixin(Arc<Value>, crate::gc::Gc<MixinOverrides>),
    /// A Capture: positional args + named args.
    /// Both fields are boxed to keep `Value` small (the inline `Vec` + `HashMap`
    /// otherwise made this the largest variant, inflating every `Value`).
    /// The double indirection is deliberate (`box_collection` fires now that
    /// the repr is private — the lint skips public API).
    Capture {
        #[allow(clippy::box_collection)]
        positional: Box<Vec<Value>>,
        #[allow(clippy::box_collection)]
        named: Box<ValueMap>,
    },
    /// A *named variable reference*: an argument (or pair value, or `:=` RHS)
    /// tagged with the name of the variable it was read from, so that `is rw` /
    /// `is raw` binding, `:=` and `\($a)` can alias the caller's container
    /// rather than snapshot its value. Produced by `OpCode::WrapVarRef`, and
    /// stripped again by the binder (`unwrap_varref_value`) — so it is a
    /// *transient* wrapper that never reaches user-visible value space.
    VarRef {
        name: Symbol,
        value: Box<Value>,
        /// Source-element index, for a reference into a slurpy's element.
        index: Option<u32>,
        /// The local slot the variable occupied at the `WrapVarRef` site, when
        /// it was a local of the emitting frame. Shadow slots give several
        /// slots the same name, so a by-name slot search (`rposition`) can pick
        /// a dead shadow's slot; this records the binding that was actually in
        /// scope (see `capture_var_cell_inner`).
        slot: Option<u32>,
        /// The variable's declared type as the `WrapVarRef` site resolved it
        /// (ADR-13757).
        declared: VarRefDeclared,
    },
    /// Unicode normalization form types (NFC, NFD, NFKC, NFKD).
    /// `form` is one of "NFC", "NFD", "NFKC", "NFKD". A shared `Gc` node:
    /// a Uni is a mutable codepoint array, so clones share it.
    Uni(crate::gc::Gc<UniData>),
    /// A RakuAST node — a user-facing AST node (ADR-0011). Immutable tree of
    /// child `Value`s. Shared: its address is the node's identity.
    RakuAst(Arc<crate::rakuast::RakuAstNode>),
    /// A Proxy container with FETCH and STORE callbacks.
    Proxy {
        fetcher: Box<Value>,
        storer: Box<Value>,
        /// Subclass name and shared mutable attributes (for Proxy subclasses)
        subclass: Option<(Symbol, ProxySubclassAttrs)>,
        /// When true, this Proxy has been decontainerized via .VAR and should not auto-FETCH
        decontainerized: bool,
        /// Set only by `.VAR`: the Proxy is its own container *object*, so a
        /// store boundary lands it as a value (no FETCH) instead of reading it.
        var_object: bool,
    },
    /// A parametric role type, e.g. `R1[C1]` or `R1[C1, C2]`.
    /// `base_name` is the role name, `type_args` are the type arguments.
    ParametricRole {
        base_name: Symbol,
        type_args: Vec<Value>,
    },
    /// A type object created by Metamodel::Primitives.create_type.
    /// `how` is the meta-object (HOW), `repr` is the REPR name, `name` is the type
    /// name. Boxed payload to keep `Value` small.
    CustomType(Box<CustomTypeData>),
    /// An instance of a custom type (created by .CREATE on a CustomType).
    /// Boxed payload to keep `Value` small (this variant has six fields).
    CustomTypeInstance(Box<CustomTypeInstanceData>),
    /// A Scalar container wrapping a value (from `.item` or `$()`).
    /// Prevents one level of flattening in list/array context.
    Scalar(Box<Value>),
    /// A shared mutable Scalar container for `:=` binding.
    /// Two variables bound together share the same `ContainerRef`. Its flavor
    /// is per holder and never changes the shared cell.
    ContainerRef(Gc<crate::value::ContainerCell>, ContainerRefFlavor),
    /// An explicit view of a `ContainerRef` returned by `.VAR`.
    ///
    /// It carries the same cell identity as `ContainerRef`, but stays distinct
    /// so dispatch can tell a reflected container from an aliased value.
    ContainerView(Gc<crate::value::ContainerCell>),
    /// A lazy thunk: wraps a Sub that is evaluated on first access and cached.
    /// Used by `lazy { ... }` statement prefix.
    LazyThunk(Arc<LazyThunkData>),
    /// A deferred write-through reference to a (possibly not-yet-existent) hash
    /// entry reached by `path` from `hash`. This is the sole survivor of the old
    /// slot-reference era — NOT a stale Arc+index back-reference, but a vivification
    /// token that cannot be a `ContainerRef` cell because its target entry does
    /// not exist yet (binding to a missing key must not pollute `:exists` /
    /// iteration until the first write — see `t/phantom-entry-bind.t`).
    ///
    /// - Reading returns the current value at the path (or `Any` if any level is
    ///   missing/of the wrong kind), without creating anything.
    /// - Writing walk-creates the intermediate containers and inserts at the
    ///   terminal slot.
    /// - `path.len() == 1` is the single-key case (`$b := %h<x>`); a longer path
    ///   is a deferred nested bind (`$b := %h<a><b>`), accumulated one subscript
    ///   at a time by `exec_index_autovivify_lazy_op`.
    ///
    /// Each step records whether the subscript was associative or positional
    /// ([`EntryStep`]), so the walk-create makes the container the *next* step
    /// asks for: `%h<g>[0] = 'x'` autovivifies `{:g($["x"])}`. Before the steps
    /// were typed, every step was a `String` key and that same write produced
    /// `{:g(${"0" => "x"})}`. The root ([`EntryRoot`]) is a `Hash` for a token
    /// minted by `hash_slot_ref` / `hash_autovivify`, or the shared cell an
    /// empty array element was already promoted to.
    ///
    /// It also serves `is raw` reduce lvalue descent (`hash_autovivify`), where
    /// the entry is eagerly created first so the path is always length 1 —
    /// those tokens set `eager: true` and reads see through to the (already
    /// created) plain entry value. A deferred bind token (`eager: false`)
    /// connects on read ONLY via the `ContainerRef` cell installed by a write
    /// through the bound var: with in-place hash writes (container identity
    /// §3) an independent `%g<x><y> = 42` reaches the token's captured root,
    /// and rakudo does not retro-bind that (t/phantom-entry-bind.t).
    HashEntryRef {
        root: EntryRoot,
        path: Vec<EntryStep>,
        eager: bool,
    },
}

impl Value {
    /// Whether two values hold the same representation variant. Wall-safe
    /// replacement for `std::mem::discriminant` on the pre-seal `enum Value`:
    /// compares the NaN-box words' variant tags (companion-field kinds — the
    /// six Array kinds, itemized Hash, mutable Set/Bag/Mix, the four Junction
    /// kinds, boxed Int — collapse onto their `ValueRepr` discriminant).
    #[inline]
    pub fn same_variant(&self, other: &Value) -> bool {
        self.0.variant_tag() == other.0.variant_tag()
    }
}

/// The 3b-1 step-B **internal wall** seam (see
/// `docs/nanbox-3b1-step-b-design.md` §4). `src/value/` code that today names
/// `ValueRepr::` in a *place* expression — a pattern on `.0`, a `&mut` into the
/// enum — migrates onto these three entry points (or `view()` for borrowed
/// reads), because after the representation flip there is no enum place to
/// borrow: the storage is a packed 8-byte word. While the enum IS the storage
/// these are identities, so each migration slice is byte-identical.
///
/// `ValueRepr` itself survives the flip as the transient *working* enum:
/// naming it in owned expressions (constructing one to pass to `from_repr`,
/// matching one returned by `into_repr`) stays valid forever.
impl Value {
    /// Decompose into the working representation enum (owned decode seam):
    /// the NaN-box tag decode. Pointer payloads move (no refcount traffic);
    /// shared multi-field boxes clone field-wise.
    #[inline]
    pub(in crate::value) fn into_repr(self) -> ValueRepr {
        self.0.into_repr()
    }

    /// Rebuild from the working representation enum (construction seam for
    /// struct-like variants; tuple/unit variants keep their named shims
    /// below): the NaN-box tag-packing encode.
    #[inline]
    pub(in crate::value) fn from_repr(repr: ValueRepr) -> Value {
        Value(nanbox::NanBox::from_repr(repr))
    }

    /// Edit the representation in place (mutation seam): decode to the
    /// working enum, run `f`, re-pack — so `f` must not assume its edits
    /// alias other holders (no site does; aliased container mutation goes
    /// through the pointee, not the repr). If `f` unwinds, `self` is left
    /// `Nil` — acceptable, the value is torn mid-edit either way.
    #[inline]
    pub(in crate::value) fn with_repr_mut<R>(&mut self, f: impl FnOnce(&mut ValueRepr) -> R) -> R {
        let mut repr = std::mem::replace(&mut self.0, nanbox::NanBox::NIL).into_repr();
        let out = f(&mut repr);
        self.0 = nanbox::NanBox::from_repr(repr);
        out
    }
}

/// Variant-named constructor shims for the tuple/unit variants of
/// `ValueRepr`, so the `Value::Int(..)` / `Value::Nil` *expression* sites
/// inside `src/value/` compile unchanged across the newtype seal (patterns
/// cannot resolve to functions/consts, so every pattern site was rewritten to
/// `Value::from_repr(ValueRepr::..)`). Private to `crate::value` like the repr itself —
/// outside the module these do not exist, which is the seal. In 3b-1 step B
/// these bodies become the NaN-box tag-packing constructors, so construction
/// is already funneled through the single place the flip will edit.
/// Struct-like variants (`Instance { .. }`, `Capture { .. }`, ...) cannot be
/// shimmed as functions; their sites construct `Value::from_repr(ValueRepr::.. { .. })`.
#[allow(non_snake_case, non_upper_case_globals, dead_code)]
impl Value {
    pub(in crate::value) const Nil: Value = Value(nanbox::NanBox::NIL);
    pub(in crate::value) const Whatever: Value = Value(nanbox::NanBox::WHATEVER);
    pub(in crate::value) const HyperWhatever: Value = Value(nanbox::NanBox::HYPER_WHATEVER);

    #[inline]
    pub(in crate::value) fn Int(v: i64) -> Value {
        Value(nanbox::NanBox::from_int(v))
    }
    #[inline]
    pub(in crate::value) fn BigInt(v: Arc<NumBigInt>) -> Value {
        Value::from_repr(ValueRepr::BigInt(v))
    }
    #[inline]
    pub(in crate::value) fn Num(v: f64) -> Value {
        Value::from_repr(ValueRepr::Num(v))
    }
    #[inline]
    pub(in crate::value) fn Str(v: Arc<StrBody>) -> Value {
        Value::from_repr(ValueRepr::Str(v))
    }
    #[inline]
    pub(in crate::value) fn Bool(v: bool) -> Value {
        Value::from_repr(ValueRepr::Bool(v))
    }
    #[inline]
    pub(in crate::value) fn Range(a: i64, b: i64) -> Value {
        Value::from_repr(ValueRepr::Range(a, b))
    }
    #[inline]
    pub(in crate::value) fn RangeExcl(a: i64, b: i64) -> Value {
        Value::from_repr(ValueRepr::RangeExcl(a, b))
    }
    #[inline]
    pub(in crate::value) fn RangeExclStart(a: i64, b: i64) -> Value {
        Value::from_repr(ValueRepr::RangeExclStart(a, b))
    }
    #[inline]
    pub(in crate::value) fn RangeExclBoth(a: i64, b: i64) -> Value {
        Value::from_repr(ValueRepr::RangeExclBoth(a, b))
    }
    #[inline]
    pub(in crate::value) fn Array(data: crate::gc::Gc<ArrayData>, kind: ArrayKind) -> Value {
        Value::from_repr(ValueRepr::Array(data, kind))
    }
    #[inline]
    pub(in crate::value) fn Hash(data: Gc<HashData>, itemized: bool) -> Value {
        Value::from_repr(ValueRepr::Hash(data, itemized))
    }
    #[inline]
    pub(in crate::value) fn Rat(n: i64, d: i64) -> Value {
        Value::from_repr(ValueRepr::Rat(n, d))
    }
    #[inline]
    pub(in crate::value) fn FatRat(n: i64, d: i64) -> Value {
        Value::from_repr(ValueRepr::FatRat(n, d))
    }
    #[inline]
    pub(in crate::value) fn BigRat(n: Box<NumBigInt>, d: Box<NumBigInt>, is_fat: bool) -> Value {
        Value::from_repr(ValueRepr::BigRat(n, d, is_fat))
    }
    #[inline]
    pub(in crate::value) fn Complex(re: f64, im: f64) -> Value {
        Value::from_repr(ValueRepr::Complex(re, im))
    }
    #[inline]
    pub(in crate::value) fn Set(data: crate::gc::Gc<SetData>, mutable: bool) -> Value {
        Value::from_repr(ValueRepr::Set(data, mutable))
    }
    #[inline]
    pub(in crate::value) fn Bag(data: crate::gc::Gc<BagData>, mutable: bool) -> Value {
        Value::from_repr(ValueRepr::Bag(data, mutable))
    }
    #[inline]
    pub(in crate::value) fn Mix(data: crate::gc::Gc<MixData>, mutable: bool) -> Value {
        Value::from_repr(ValueRepr::Mix(data, mutable))
    }
    #[inline]
    pub(in crate::value) fn Package(sym: Symbol) -> Value {
        Value::from_repr(ValueRepr::Package(sym))
    }
    #[inline]
    pub(in crate::value) fn Pair(key: String, val: Value) -> Value {
        Value::from_repr(ValueRepr::Pair(crate::gc::Gc::new(PairData {
            key: PairKey::String(key),
            value: val,
            source: None,
            which_id: Default::default(),
        })))
    }
    #[inline]
    pub(in crate::value) fn ValuePair(key: Value, val: Value) -> Value {
        Value::from_repr(ValueRepr::ValuePair(crate::gc::Gc::new(PairData {
            key: PairKey::Value(key),
            value: val,
            source: None,
            which_id: Default::default(),
        })))
    }
    #[inline]
    pub(in crate::value) fn Regex(pat: Arc<String>) -> Value {
        Value::from_repr(ValueRepr::Regex(pat))
    }
    #[inline]
    pub(in crate::value) fn RegexWithAdverbs(adv: Box<RegexAdverbs>) -> Value {
        Value::from_repr(ValueRepr::RegexWithAdverbs(adv))
    }
    #[inline]
    pub(in crate::value) fn RegexCaptured(data: Arc<RegexClosure>) -> Value {
        Value::from_repr(ValueRepr::RegexCaptured(data))
    }
    #[inline]
    pub(in crate::value) fn Sub(data: crate::gc::Gc<SubData>) -> Value {
        Value::from_repr(ValueRepr::Sub(data))
    }
    #[inline]
    pub(in crate::value) fn WeakSub(data: crate::gc::WeakGc<SubData>) -> Value {
        Value::from_repr(ValueRepr::WeakSub(data))
    }
    #[inline]
    pub(in crate::value) fn Seq(body: Arc<SeqBody>) -> Value {
        Value::from_repr(ValueRepr::Seq(body))
    }
    #[inline]
    pub(in crate::value) fn HyperSeq(body: Arc<SeqBody>) -> Value {
        Value::from_repr(ValueRepr::HyperSeq(body))
    }
    #[inline]
    pub(in crate::value) fn RaceSeq(body: Arc<SeqBody>) -> Value {
        Value::from_repr(ValueRepr::RaceSeq(body))
    }
    #[inline]
    pub(in crate::value) fn Slip(items: Arc<Vec<Value>>, itemized: bool) -> Value {
        Value::from_repr(ValueRepr::Slip(items, itemized))
    }
    /// A new `Slip` sharing the `ArrayData` node `data` (ADR-17658): its own
    /// object, over `data`'s live elements.
    #[inline]
    pub fn slip_shared(data: crate::gc::Gc<ArrayData>) -> Value {
        Value::from_repr(ValueRepr::SlipShared(
            crate::gc::Gc::new(SlipNode::new(data)),
            false,
        ))
    }
    #[inline]
    pub(in crate::value) fn LazyList(data: crate::gc::Gc<LazyList>) -> Value {
        Value::from_repr(ValueRepr::LazyList(data))
    }
    #[inline]
    pub(in crate::value) fn Promise(p: SharedPromise) -> Value {
        Value::from_repr(ValueRepr::Promise(p))
    }
    #[inline]
    pub(in crate::value) fn Channel(c: SharedChannel) -> Value {
        Value::from_repr(ValueRepr::Channel(c))
    }
    #[inline]
    pub(in crate::value) fn Mixin(
        inner: Arc<Value>,
        overrides: crate::gc::Gc<MixinOverrides>,
    ) -> Value {
        Value::from_repr(ValueRepr::Mixin(inner, overrides))
    }
    #[inline]
    pub(in crate::value) fn Uni(data: crate::gc::Gc<UniData>) -> Value {
        Value::from_repr(ValueRepr::Uni(data))
    }
    #[inline]
    pub(in crate::value) fn RakuAst(data: Arc<crate::rakuast::RakuAstNode>) -> Value {
        Value::from_repr(ValueRepr::RakuAst(data))
    }
    #[inline]
    pub(in crate::value) fn CustomType(data: Box<CustomTypeData>) -> Value {
        Value::from_repr(ValueRepr::CustomType(data))
    }
    #[inline]
    pub(in crate::value) fn CustomTypeInstance(data: Box<CustomTypeInstanceData>) -> Value {
        Value::from_repr(ValueRepr::CustomTypeInstance(data))
    }
    #[inline]
    pub(in crate::value) fn Scalar(inner: Box<Value>) -> Value {
        Value::from_repr(ValueRepr::Scalar(inner))
    }
    #[inline]
    pub(in crate::value) fn ContainerRef(cell: Gc<crate::value::ContainerCell>) -> Value {
        Value::from_repr(ValueRepr::ContainerRef(cell, ContainerRefFlavor::Plain))
    }
    #[inline]
    pub(in crate::value) fn ContainerRefItemized(cell: Gc<crate::value::ContainerCell>) -> Value {
        Value::from_repr(ValueRepr::ContainerRef(
            cell,
            ContainerRefFlavor::SharedItemized,
        ))
    }
    #[inline]
    pub(in crate::value) fn ContainerView(cell: Gc<crate::value::ContainerCell>) -> Value {
        Value::from_repr(ValueRepr::ContainerView(cell))
    }
    #[inline]
    pub(in crate::value) fn LazyThunk(data: Arc<LazyThunkData>) -> Value {
        Value::from_repr(ValueRepr::LazyThunk(data))
    }
}

/// Boxed payload of [`Value::CustomTypeInstance`] (an instance of a type created
/// via Metamodel::Primitives.create_type + `.CREATE`). Boxed to keep `Value` small.
#[derive(Debug, Clone)]
pub struct CustomTypeInstanceData {
    pub type_id: u64,
    pub how: Box<Value>,
    pub repr: String,
    pub type_name: Symbol,
    pub attributes: Arc<ValueMap>,
    pub id: u64,
}

/// Boxed payload of [`Value::CustomType`] (a type object from create_type).
#[derive(Debug, Clone)]
pub struct CustomTypeData {
    pub how: Box<Value>,
    pub repr: String,
    pub name: Symbol,
    pub id: u64,
}

/// Boxed payload of [`Value::Uni`] (a Uni in a normalization form).
///
/// A `Uni` IS its codepoints: rakudo declares it `is repr('VMArray')
/// is array_type(uint32)`, and nqp code treats one as exactly that — indexing
/// it with `nqp::atpos_i`, consuming it with `nqp::shift_i`, and rewriting it
/// in place with `nqp::splice` (upstream `JSON::Fast`'s escaper and its string
/// scanner are both written that way). So the codepoints are the stored form
/// and [`UniData::text`] derives the string, not the other way round: holding
/// the normalized `String` instead left a Uni with no element store at all, so
/// `nqp::elems` answered 0 and the escaper silently emitted unescaped JSON.
///
/// `codes` is a packed `uint32` store ([`UniCodes`]) held inline: the whole
/// `UniData` is the payload of one shared `Gc` node (`Kind::Uni`), so two
/// clones of one Uni value share one codepoint store, the way two references
/// to a VMArray do, and building a Uni is one allocation for the node (plus
/// the buffer once it holds codepoints) rather than an `Arc` around a second
/// `Gc` (#8673).
#[derive(Debug)]
pub struct UniData {
    /// The normalization form (`NFD`, `NFC`, ...), or empty for a plain
    /// `Uni`. Borrowed for the form names, which are interned and so live
    /// for the process: building a Uni of a named form allocates no `String`.
    pub form: std::borrow::Cow<'static, str>,
    pub codes: UniCodes,
}

impl UniData {
    /// A Uni in normalization form `form` holding `codes`.
    // Cost: O(1) (the vector is moved in).
    pub fn new(form: impl Into<std::borrow::Cow<'static, str>>, codes: Vec<u32>) -> Self {
        UniData {
            form: form.into(),
            codes: UniCodes::from_vec(codes),
        }
    }

    /// The codepoints, as a plain vector.
    // Cost: O(e), e = codepoints.
    pub fn codepoints(&self) -> Vec<u32> {
        self.codes.as_slice().to_vec()
    }

    /// The string these codepoints spell. A codepoint that is not a Unicode
    /// scalar value (a lone surrogate, which a VMArray of uint32 can hold but
    /// a Rust `String` cannot) becomes U+FFFD rather than disappearing.
    // Cost: O(e), e = codepoints.
    pub fn text(&self) -> String {
        self.codes
            .as_slice()
            .iter()
            .map(|&c| char::from_u32(c).unwrap_or(char::REPLACEMENT_CHARACTER))
            .collect()
    }

    /// How many codepoints this Uni holds.
    // Cost: O(1).
    pub fn len(&self) -> usize {
        self.codes.len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

impl crate::gc::Trace for UniData {
    // A form name and a packed codepoint buffer hold no `Value`, so a Uni
    // node has no `Gc` child.
    fn trace(&self, _visit: &mut dyn FnMut(&crate::gc::ErasedGc)) {}

    fn currently_acyclic(&self) -> bool {
        true
    }
}

/// Source-level adverb spellings retained on a parsed regex value.
pub type RegexSourceAdverbs = Arc<Vec<(String, Option<String>)>>;

/// Boxed payload of [`Value::RegexWithAdverbs`] (a regex literal carrying adverbs).
#[derive(Debug, Clone)]
pub struct RegexAdverbs {
    pub pattern: Arc<String>,
    pub global: bool,
    pub exhaustive: bool,
    pub overlap: bool,
    /// The `:x` argument's value (a count, a Range of counts or `*`), patched
    /// in where the match runs (`OpCode::PatchRegexAdverbX`).
    pub repeat: Option<Value>,
    /// The `:nth` argument's value (an index, a list, a Range, a Callable or
    /// a Junction of them), patched in where the match runs
    /// (`OpCode::PatchRegexAdverbNth`).
    pub nth: Option<Value>,
    pub pos: bool,
    /// Literal position argument of `:pos(N)` (anchor the match to start
    /// exactly at character offset N). `None` means `:pos` without an explicit
    /// argument, which anchors at the previous match's `$/.to` (or 0).
    pub pos_value: Option<usize>,
    pub continue_: bool,
    /// Literal position argument of `:continue(N)` / `:c(N)` (start searching
    /// from character offset N). `None` falls back to `$/.to` (or 0).
    pub continue_value: Option<usize>,
    pub ignore_case: bool,
    pub sigspace: bool,
    pub samecase: bool,
    pub samespace: bool,
    /// Source-level adverb spellings, retained for `.gist`/`.raku` after the
    /// execution pattern has been normalized with inline modifiers.
    pub source_adverbs: Option<RegexSourceAdverbs>,
    /// The pattern as written, for `.gist`/`.raku`, when `pattern` no longer
    /// spells it: the nested-BEGIN lift takes a `BEGIN` that already ran out
    /// of the execution text (#20868). `None` shows `pattern`.
    pub display_pattern: Option<Arc<str>>,
    /// The defining scope this literal closed over, when its pattern embeds
    /// code — see [`RegexClosure`]. `None` for every ordinary literal.
    pub captured: Option<Arc<ValueMap>>,
    /// The defining scope's `$_`, captured when the literal escaped — see
    /// [`RegexClosure::topic`].
    pub topic: Option<Value>,
    /// Source-level provenance for a parser-created static regex. This is
    /// separate from the execution spelling in `pattern`: the runtime may
    /// carry normalized prefixes there, while RakuAST and the execution
    /// lowerer need the parser's structural tree.
    pub source_tree: Option<Arc<crate::regex_tree::RegexTree>>,
    /// This code object's never-reused identity — see [`RegexId`].
    pub id: RegexId,
    /// The name `Code.set_name` gave this regex — see [`RegexClosure::name`].
    /// Every alias shares the payload (one `Arc` inside the NaN box), so a
    /// rename is seen through all of them.
    pub name: RegexName,
}

/// The never-reused id of a regex payload, what `Regex.WHICH` reports.
///
/// A regex is a `Code` object: every evaluation of its literal mints a new
/// payload (`Value::fresh_regex_code_object`), and every alias of one value
/// shares it. The payload's address already tells two *live* values apart
/// (`===`), but a `.WHICH` string outlives the value it names, and a freed
/// payload's address is soon reused. Cloning a payload builds a new code
/// object, so it draws a new id.
pub struct RegexId(u64);

/// Opaque on purpose: a regex literal's `Debug` rendering feeds the AST
/// declaration fingerprints (`identity_hash.rs`), which must agree across two
/// parses of the same source — and two parses mint two ids.
impl std::fmt::Debug for RegexId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("RegexId(..)")
    }
}

impl RegexId {
    // Cost: O(1).
    pub fn get(&self) -> u64 {
        self.0
    }
}

impl Default for RegexId {
    // Cost: O(1).
    fn default() -> Self {
        static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
        Self(NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed))
    }
}

impl Clone for RegexId {
    // Cost: O(1).
    fn clone(&self) -> Self {
        Self::default()
    }
}

/// Boxed payload of [`Value::RegexCaptured`]: a code-bearing regex literal
/// together with the snapshot of its defining lexical scope.
///
/// A Raku regex is a closure over the scope it was written in, so the code
/// embedded in its pattern must resolve free variables against the scope where
/// the *literal* was evaluated, not against whatever env happens to be live at
/// match time. mutsu stores a regex as a pattern string, so the scope has to
/// ride along with the value; the match entry points install `scope` into the
/// env around the match and restore it afterwards.
#[derive(Debug, Clone)]
pub struct RegexClosure {
    pub pattern: Arc<String>,
    /// Captured lexicals, keyed the way `env` keys them (`$x` -> `x`,
    /// `@x`/`%x`/`&x` keep their sigil).
    pub scope: Option<Arc<ValueMap>>,
    /// Source-level provenance for a static regex value. A source-only value
    /// has no defining lexical scope, so `scope` is `None`; code-bearing
    /// regexes keep `source_tree` as `None` until dynamic tree nodes exist.
    pub source_tree: Option<Arc<crate::regex_tree::RegexTree>>,
    /// The signature an *anonymous* declarator term carried
    /// (`token ($x) { $x \d+ }`). A regex is a routine, so its parameters
    /// have to ride along with the value: there is no named `token_defs`
    /// entry to look them up on, and a subrule reference (`<&$re('a')>`)
    /// binds them at match time — see
    /// `Interpreter::instantiate_regex_value_with_args`.
    pub signature: Option<Arc<Vec<crate::ast::ParamDef>>>,
    /// The `$_` of the scope the literal was written in, captured when the
    /// literal's value escapes (`{ /foo/ }`, `my $r = /foo/`). `Regex.Bool`
    /// matches against the regex's *lexical* `$_`, not the caller's:
    /// `my &f = { /foo/ }; so f("foo")` is `True` in Rakudo. An env-held `$_`
    /// is captured as its shared `ContainerRef` cell, so a later assignment
    /// in the defining scope is seen while a `for`/routine rebind is not
    /// (#9396); a `$_` held in a local slot is captured by value.
    /// `None` means "use the `$_` visible where the regex is boolified".
    pub topic: Option<Value>,
    /// The verbatim declaration text (`token foo { ... }`) of a grammar
    /// `token`/`rule`/`regex` declaration -- what `Regex.gist` prints.
    pub declared_source: Option<Arc<str>>,
    /// This code object's never-reused identity — see [`RegexId`].
    pub id: RegexId,
    /// The name `Code.set_name` gave this regex (`Regex.name`). A Raku regex
    /// is a code object with identity, so renaming it is seen through every
    /// alias of the value: the cell lives in the shared `Arc` payload.
    pub name: RegexName,
}

/// The mutable name of a [`RegexClosure`] (`$regex.set_name('x')`).
///
/// Stored as an interned [`Symbol`] id so a rename is one atomic store into
/// the shared payload; cloning the payload snapshots the current name.
pub struct RegexName(std::sync::atomic::AtomicU32);

impl Default for RegexName {
    fn default() -> Self {
        Self::new(None)
    }
}

impl RegexName {
    const UNSET: u32 = u32::MAX;

    /// A cell holding `name` (or no name).
    pub fn new(name: Option<Symbol>) -> Self {
        Self(std::sync::atomic::AtomicU32::new(
            name.map_or(Self::UNSET, |s| s.id()),
        ))
    }

    /// The name set by `set_name`, if any.
    // Cost: O(1).
    pub fn get(&self) -> Option<Symbol> {
        match self.0.load(std::sync::atomic::Ordering::Relaxed) {
            Self::UNSET => None,
            id => Some(Symbol::from_id(id)),
        }
    }

    /// Rename the regex.
    // Cost: O(1).
    pub fn set(&self, name: Symbol) {
        self.0
            .store(name.id(), std::sync::atomic::Ordering::Relaxed);
    }
}

impl Clone for RegexName {
    fn clone(&self) -> Self {
        Self::new(self.get())
    }
}

impl std::fmt::Debug for RegexName {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("RegexName").field(&self.get()).finish()
    }
}

pub use crate::token_kind::VersionPart;

/// Specification for a lazy infinite sequence (e.g. `1...*`, `2, 4 ... *`).
/// Stored in `LazyList` to allow on-demand element generation beyond the
/// initially cached seed elements.
#[derive(Debug, Clone)]
pub enum SequenceSpec {
    /// Arithmetic progression: next = last + step
    Arithmetic { step: i64 },
    /// Geometric progression: next = last * num / den
    GeometricRat { num: i64, den: i64 },
    /// Geometric progression with floating-point ratio
    Geometric { ratio: f64 },
    /// Infinite `.roll(*)`: each additional element is an independent
    /// uniform-random pick from `pool` (unlike Arithmetic/Geometric, this
    /// never terminates and has no fixed "next" formula beyond the pool).
    RollPool(Vec<Value>),
    /// Successor stepping: next = `last.succ` (an unbounded Range of any
    /// element type, see `runtime::unbounded_range`).
    Succ,
}

/// Specification for a lazy scan (triangle) reduction.
/// Stored in `LazyList` to allow on-demand element computation.
#[derive(Debug, Clone)]
pub struct ScanSpec {
    /// The base operator name (e.g. "+", "*", "~").
    pub op: String,
    /// The routine `op` names where the reduction was written (`[\\[&f]]`):
    /// a later step runs outside that frame.
    pub callable: Option<Value>,
    /// Whether to negate the result of each step.
    pub negate: bool,
    /// The source value to iterate over (typically a Range variant).
    pub source: Value,
    /// The accumulator state after the last computed element.
    pub accumulator: Option<Value>,
    /// The number of source elements already scanned. Starts out equal to the
    /// cache length; a front mutation of a lazy `@`-array changes the cache
    /// but not this count (#10861).
    pub computed_count: usize,
}

/// A single lazy `map`/`grep` stage applied to a source, pulled element by
/// element. Chains nest: the `source` of one [`MapGrepSpec`] can itself be a
/// `LazyList` carrying another [`MapGrepSpec`], so `(1..Inf).map(...).grep(...)`
/// becomes a grep stage whose source is the map stage. See
/// [`crate::value::LazyList::lazy_pipe`].
#[derive(Debug, Clone)]
pub struct MapGrepSpec {
    /// The source to pull elements from (infinite `Range`, or another lazy
    /// `LazyList`). Pulled one element at a time via the VM.
    pub source: Value,
    /// The `map`/`grep` callback (a `Sub`, `WhateverCode`, regex, …).
    pub func: Value,
    /// `true` for `grep` (filter), `false` for `map` (transform).
    pub is_grep: bool,
    /// Index of the next element to pull from `source`.
    pub source_idx: usize,
    /// `true` once `source` reported exhaustion (finite source ran out).
    pub done: bool,
    /// When set on a stage that is no `grep`, it ignores `func` and emits an
    /// index-based transform of each source element (`.pairs`/`.antipairs`/`.kv`), using
    /// `source_idx` as the positional key. Lets these methods stay lazy over a
    /// lazy source instead of materializing it. On a `grep` stage it is the
    /// form of an accepted element (`:k`, `:kv`, `:p`).
    pub index_transform: Option<IndexTransform>,
    /// When set, this stage ignores `func`/`is_grep`/`index_transform` and is
    /// driven by a stateful list adaptor (`.skip`, `.rotor`, `.unique`, `Z`,
    /// `X`, `roundrobin`, ...) that pulls from `source` (and, for the
    /// multi-operand adaptors, from its own operands) on demand. See
    /// [`PipeAdaptor`] and `vm/vm_helpers_lazy_adaptor.rs`.
    pub adaptor: Option<Box<PipeAdaptor>>,
    /// A lazy list a `map` callback slipped that cannot be seen to end (#14295),
    /// with the index of its next element: the stage reads it before it calls
    /// the callback again, as Rakudo's map iterator does. `None` when the last
    /// callback result was a plain value or a Slip that ended.
    pub pending_slip: Option<(Value, usize)>,
    /// The built-in call this stage stands for (`unique` with its arguments),
    /// when its source is a `.map` / `.grep` nothing has read: a consumer that
    /// reads the whole stage makes that call on the source instead of stepping
    /// it (#24307). The arguments are plain numbers and `Pair`s of `Bool`s.
    pub whole_call: Option<(crate::symbol::Symbol, Vec<Value>)>,
    /// The stage reads a `.map` / `.grep`, directly or through other stages,
    /// so it ends, and a pure reader may run it as it runs the `.map` itself.
    pub over_map_grep: bool,
}

/// A stateful iterator adaptor over one or more pull sources, carried by a
/// [`MapGrepSpec`]. Each pull step consumes what it needs from its source(s)
/// and emits zero or more elements, so the adaptor works identically over a
/// finite reified list and an infinite one (`(1..*).map(...).rotor(2)`,
/// `(1..*) Z (1..*)`) -- no prefix cap is ever needed (#9159).
#[derive(Debug, Clone)]
pub enum PipeAdaptor {
    /// `.skip(n)`: drop the first `remaining` source elements.
    Skip { remaining: usize },
    /// `.head(n)`: the first `n` source elements.
    Take { n: usize },
    /// `.tail(n)`: the last `n` source elements, which are known once the
    /// source has ended.
    Last { n: usize },
    /// `.head(*-n)`: the source without its last `n` elements; each element
    /// comes once the one `n` further on is there.
    ButLast { n: usize },
    /// `.map` or `.grep` with a callback taking `arity` (> 1) positionals per
    /// call. The callback is the owning spec's `func`.
    MultiMap {
        arity: usize,
        /// A `.grep`: the elements themselves, as one list, when the callback
        /// says so.
        grep: bool,
        /// How many of the `arity` positionals are required: a final chunk
        /// shorter than `arity` still calls the callback when it covers them
        /// (`-> $a, $b? { }` over an odd number of elements).
        required: usize,
        /// A lazy list the callback slipped that cannot be seen to end, with
        /// the index of its next element (see `MapGrepSpec::pending_slip`).
        pending: Option<(Value, usize)>,
    },
    /// `.rotor` / `.batch`: a cycle of `(count, gap)` chunk specs.
    Chunk {
        cycle: RotorCycle,
        /// How many specs were used, across all rounds of the cycle.
        turn: usize,
        partial: bool,
        window: list_gen_rotor::RotorWindow,
    },
    /// `.unique` / `.repeated` / `.squish`.
    Distinct(Box<DistinctState>),
    /// `.pairup`: a `Pair` as it is, any other element with the next one.
    Pairup,
    /// The source's elements, after which the reader gets this exception
    /// (`7.polymod(3, 0)`).
    Fails { exception: Value },
    /// `.produce(&op)`: running fold, emitting every intermediate value.
    Produce { op: Value, acc: Option<Value> },
    /// `.toggle(*@conditions, :$off)`: `tests` holds the conditions, read as
    /// the switch needs them. `turn` is the condition in use, `current` that
    /// condition once it is read.
    Toggle {
        tests: Value,
        turn: usize,
        current: Option<Value>,
        on: bool,
    },
    /// `Z` / `zip`: row `i` combines element `i` of every operand; ends as
    /// soon as any operand is exhausted. Uses the owning spec's `source_idx`
    /// as the row index.
    Zip {
        operands: Vec<PullOperand>,
        combine: RowCombine,
    },
    /// `X` / `cross`: the Cartesian product in odometer order (last operand
    /// fastest). An infinite later operand simply never lets an earlier one
    /// advance, exactly as in Rakudo.
    Cross {
        operands: Vec<PullOperand>,
        combine: RowCombine,
        pos: Vec<usize>,
        started: bool,
    },
    /// `roundrobin`: row `i` holds element `i` of every operand that still has
    /// one; ends when every operand is exhausted.
    Roundrobin {
        operands: Vec<PullOperand>,
        alive: Vec<bool>,
        slip: bool,
    },
    /// `LHS xx COUNT` beyond the eager limit or `xx *`: each step builds one
    /// repetition of the spec's `func` (the LHS). `remaining` is `None` for
    /// an infinite count.
    Repeat {
        remaining: Option<u64>,
        /// Each repetition is a list of its own (`(@a, 2) xx *`).
        fresh: bool,
    },
    /// A list literal with a slipped lazy tail (`(1, |[\*] 1..*)`): the
    /// `parts` are walked in order, each pulled element by element, so a
    /// genuinely lazy part is never reified past what a reader asks for.
    /// A run of plain elements is one `List` part. `part` is the part being
    /// read and `base` the output index its first element landed at.
    Concat {
        parts: Vec<Value>,
        part: usize,
        base: usize,
    },
    /// The element containers of the `Array` that is the source, whose lazy
    /// tail is stored in the array as far as the elements are asked for: a
    /// write to an element of `@lazy.values` reaches the array.
    ArrayCells,
    /// Placeholder left in the spec while a step runs (the real state is
    /// moved out for the step), so a re-entrant pull is detected.
    Busy,
}

/// The specs of a [`PipeAdaptor::Chunk`], used again from the first one after
/// the last.
#[derive(Debug, Clone)]
pub enum RotorCycle {
    /// Specs known beforehand (at least one).
    Fixed(Vec<list_gen_rotor::RotorSpec>),
    /// A list read one spec at a time, because it may not end
    /// (`(1..*).map(* + 1)`). `len` is its length once its end was seen.
    Pulled { list: Value, len: Option<usize> },
}

/// Which `unique`-family method a [`PipeAdaptor::Distinct`] implements.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DistinctMode {
    Unique,
    Repeated,
    Squish,
}

/// State of a lazy `.unique` / `.repeated` / `.squish` stage.
#[derive(Debug, Clone)]
pub struct DistinctState {
    pub mode: DistinctMode,
    pub as_fn: Option<Value>,
    pub with_fn: Option<Value>,
    /// Keys seen so far under the default `===` rule (`unique`/`repeated`).
    pub seen: crate::value::identity_index::IdentityIndex,
    /// Keys seen so far under a `:with` comparator (`unique`/`repeated`).
    pub with_seen: Vec<Value>,
    /// The previous element's key (`squish`).
    pub prev: Option<Value>,
}

/// One operand of a multi-source [`PipeAdaptor`]. Elements are pulled by
/// index through the VM, so a lazy operand is only reified as far as needed.
#[derive(Debug, Clone)]
pub enum PullOperand {
    /// Any pullable value (Range, list, lazy list, ...).
    Source(Value),
    /// A list with a trailing `*`: past its end it repeats `fill` forever.
    Extended { items: Vec<Value>, fill: Value },
    /// A list literal that slipped a lazy list in as a direct element
    /// (`(1, |map {...}, 0..*)`): in list context that child is part of the
    /// surrounding sequence, so it is walked element by element.
    Segments(Vec<Value>),
}

/// How a [`PipeAdaptor::Zip`] / [`PipeAdaptor::Cross`] turns one row of
/// operand elements into an output element.
#[derive(Debug, Clone)]
pub enum RowCombine {
    /// Plain `Z` / `X` / `zip` / `cross`: the row as a List.
    List,
    /// `Z=>`: a Pair of the two elements.
    Pair,
    /// `X~~`: smartmatch.
    SmartMatch,
    /// `Zop` / `Xop`: the infix operator folded over the row.
    Infix(crate::symbol::Symbol),
    /// `zip(..., :with(&f))` / `cross(..., :with(&f))`: the callable, folded
    /// by its associativity.
    With { func: Value },
}

/// Index-based transform applied lazily to a positional source, used by
/// `.pairs`/`.antipairs`/`.kv`/`flat` over a lazy list so they don't force it.
#[derive(Debug, Clone, Copy)]
pub enum IndexTransform {
    /// Sequence `^...`: discard the first source element while retaining the
    /// source reifier.  This cannot be implemented by trimming the current
    /// cache because the cache may contain only the sequence seed.
    SkipFirst,
    /// `.pairs`: element `i` → `Pair(i, elem)`.
    Pairs,
    /// `.antipairs`: element `i` → `Pair(elem, i)`.
    AntiPairs,
    /// `.kv`: element `i` → two flat outputs `i, elem`.
    Kv,
    /// `.keys`: element `i` → its index `i`.
    Keys,
    /// `.lazy` over an unbounded range (`(1..*).lazy`): each element passes
    /// through unchanged, so the result is a lazy `Seq` rather than the Range.
    Identity,
    /// `flat`: each pulled element is flattened (`flat_val` in List context),
    /// so `flat [2,3,4], 10, 11 ... *` spills the nested array's elements
    /// while the sequence stays lazy. The index is unused.
    Flat,
    /// `.tree`: each pulled element treed this many levels down
    /// (`flat::tree_to_depth`). The index is unused.
    Tree(usize),
}

/// What a [`CatPullSpec`] lazy list pulls from its backing source (an
/// `IO::CatHandle`, or a `Channel` for `Channel.list`/`.Seq`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CatPullMode {
    /// `.lines`: each pull reads the next line across all handles (`.get`).
    Lines,
    /// `.handles`: the first pull yields the currently-active handle, then each
    /// subsequent pull advances to the next handle (`.next-handle`).
    Handles,
    /// `Channel.list` / `.Seq`: `cat` is the Channel; each pull is one
    /// blocking `receive`, and the close ends the list. Pulling on demand lets
    /// `for $c.list { }` run its body as each item arrives (#12727) instead
    /// of only after the channel closes.
    ChannelReceive,
    /// A user `does Iterator` instance (`cat`) whose `is-lazy` is True, pulled
    /// one `pull-one` at a time by `my @a = <Seq over it>` / an `Iterable`
    /// instance assigned to an `@` array, so the array reifies on demand
    /// instead of draining a never-ending iterator (#15305). `IterationEnd`
    /// ends the list; unlike the other modes the list may be unbounded.
    UserIterator,
    /// `Supply.list` / `.Seq` of a supply backed directly by a native event
    /// channel (`Supply.interval`, a socket read stream): `cat` is the id of
    /// its receiver in `native_methods::state_supply_pull`; each pull waits for
    /// one event, and the stream's done ends the list (#17428). An emitted
    /// `Nil` is an element, not the end.
    SupplyReceive,
}

/// Lazy `IO::CatHandle.lines` / `.handles` generator. Holds the live cat
/// instance (sharing its attribute cell with the user's `$cat`), so each pull
/// reads/advances the *same* cat — letting mid-iteration changes to
/// `.chomp`/`.nl-in`/`.encoding` take effect and `.path`/`on-switch` track the
/// current handle, exactly as Rakudo's lazy iterators do.
#[derive(Debug, Clone)]
pub struct CatPullSpec {
    /// The backing `IO::CatHandle` instance (shares its `AttrCell`).
    pub cat: Value,
    /// Whether to pull lines or handles.
    pub mode: CatPullMode,
    /// `Handles` only: whether the current-active handle was already yielded.
    pub started: bool,
    /// Set once the cat is exhausted so further pulls stop.
    pub done: bool,
}

/// The bindings a scope-isolating block (`do { my $k = ...; take $k }`)
/// takes back when a lazy pull suspends inside it, which it gets back when it
/// resumes (#23764).
#[derive(Debug, Clone, Default)]
pub struct KeptBindings {
    /// Local slots, with the values they had inside the block.
    pub slots: Vec<(usize, Value)>,
    /// Bindings by name, with the values they had inside the block.
    pub env: Vec<(Symbol, Value)>,
    /// What the `temp` and `let` of a suspended block have saved.
    pub let_saves: Vec<LetSaveEntry>,
}

impl KeptBindings {
    /// The values held, for a garbage-collector walk.
    // Cost: O(1) to create, O(n) to run through, n = bindings.
    pub fn values(&self) -> impl Iterator<Item = &Value> {
        let slots = self.slots.iter().map(|(_, value)| value);
        slots
            .chain(self.env.iter().map(|(_, value)| value))
            .chain(self.let_saves.iter().flat_map(LetSaveEntry::values))
    }
}

/// Saved for-loop state for resuming a gather coroutine mid-iteration.
///
/// `inner` chains the resume state of a loop NESTED inside this one: when the
/// take-limit signal propagates out of nested loops, each enclosing loop wraps
/// the already-saved deeper state instead of overwriting the single resume
/// slot (which lost the inner position and dropped elements — see
/// t/gather-nested-loop-pull.t). A state carrying an `inner` re-enters its
/// CURRENT iteration so the nested loop can continue; a leaf state (no inner)
/// advances to the next element as before. Consumers restore `inner` into the
/// resume slot for the next loop op encountered during the body replay.
#[derive(Debug, Clone)]
pub enum ForLoopResumeState {
    /// Resume an integer-range for loop at the given current value.
    IntRange {
        current: i64,
        end_val: i64,
        inclusive: bool,
        code_id: usize,
        loop_ip: usize,
        resume_body_ip: Option<usize>,
        /// The body-relative operand stack at the suspension point, pushed back
        /// above the loop's recomputed stack base before the resumed iteration
        /// continues: what a `take` or parked `await` in the middle of an
        /// expression leaves under itself (#19830, ADR-19820 §2).
        body_stack: Vec<Value>,
        inner: Option<Box<ForLoopResumeState>>,
    },
    /// Resume a list-based for loop at the given index.
    List {
        items: Vec<Value>,
        /// The Array a compiled body's loop was reading in place when it left
        /// the iteration at `next_index` to the frame: `items` then ends with
        /// that iteration's item, and the loop goes on in this Array after it.
        live: Option<Value>,
        next_index: usize,
        /// The source tag consumed by the original ForLoop entry.  A gather
        /// coroutine resumes at the loop opcode without re-running that tag,
        /// so it must travel with the continuation for element-container
        /// bindings such as `take-rw $_`.
        container_binding: Option<(String, Option<u32>)>,
        code_id: usize,
        loop_ip: usize,
        resume_body_ip: Option<usize>,
        /// The body-relative operand stack at the suspension point, pushed back
        /// above the loop's recomputed stack base before the resumed iteration
        /// continues: what a `take` or parked `await` in the middle of an
        /// expression leaves under itself (#19830, ADR-19820 §2).
        body_stack: Vec<Value>,
        /// What a collecting loop (`my @r = do for ...`) had gathered from the
        /// iterations before the suspension; the resumed loop continues
        /// collecting onto it (#21727). Empty for a sink loop.
        collected: Vec<Value>,
        inner: Option<Box<ForLoopResumeState>>,
    },
    /// Resume a lazy-gather for loop at the given element index.
    LazyGather {
        lazy_list: crate::gc::Gc<LazyList>,
        next_index: usize,
        code_id: usize,
        loop_ip: usize,
        resume_body_ip: Option<usize>,
        inner: Option<Box<ForLoopResumeState>>,
    },
    /// Resume a C-style / `loop` / `while` loop. These loops carry no iteration
    /// index — their state lives entirely in locals/env — so the marker only
    /// signals "we suspended inside this loop; re-enter it" and keeps the VM ip
    /// parked on the loop opcode across a gather coroutine suspend.
    CStyleLoop {
        inner: Option<Box<ForLoopResumeState>>,
        /// The suspension came from a loop nested in the body (`inner` is
        /// set), part-way through an iteration: re-enter that iteration's body
        /// directly instead of re-checking the condition (a condition with
        /// side effects, `while $i++ < 3`, would otherwise run twice) and,
        /// for a C-style loop, without having run the step yet.
        in_body: bool,
        /// `(code_id, ip)` of the loop opcode itself. Not used to match the
        /// marker to its loop (any `loop`/`while` op consumes one); only an
        /// enclosing `TryCatch` region reads it to know which op to re-enter,
        /// and the loop itself before honouring `resume_body_ip`.
        site: (usize, usize),
        /// The suspension was a `take` in this loop's own body: the body ip
        /// right after it, where the resumed iteration continues (#21421).
        resume_body_ip: Option<usize>,
        /// The body-relative operand stack at that `take`, pushed back before
        /// the body continues at `resume_body_ip`.
        body_stack: Vec<Value>,
    },
    /// Resume a sunk lazy `map`/`grep` pipe (`OpCode::SinkPop` on a bare lazy
    /// `Seq`) that suspended between two of its elements. The pipe stays on
    /// the saved stack and the saved ip stays on the `SinkPop`, so the
    /// marker only tells the driver to keep that ip (and the op that the next
    /// pull continues the pipe rather than starting a new sink).
    SunkPipe {
        /// `(code_id, ip)` of the `SinkPop` to re-enter; an enclosing
        /// `TryCatch` region reads it to know which op to continue at.
        site: (usize, usize),
    },
    /// Resume a `try`/CATCH/CONTROL region (`OpCode::TryCatch`) whose protected
    /// body suspended. The take-limit signal is a coroutine suspension, not an
    /// exception, so the region neither runs its handlers nor ends: re-entering
    /// the `TryCatch` op at `loop_ip` re-registers the handlers and continues
    /// the body at `resume_ip` (right after the take, or at the nested loop op
    /// whose state is chained in `inner`).
    TryCatch {
        code_id: usize,
        loop_ip: usize,
        resume_ip: usize,
        /// The body-relative operand stack at the suspension point, pushed back
        /// above the loop's recomputed stack base before the resumed iteration
        /// continues: what a `take` or parked `await` in the middle of an
        /// expression leaves under itself (#19830, ADR-19820 §2).
        body_stack: Vec<Value>,
        /// The names a bare block (`OpCode::BlockScope`) or branch had declared, which
        /// are its own again when the block resumes. Empty for other regions.
        declared: Vec<Symbol>,
        /// What a scope-isolating `do` block's exit reverted. Empty for other
        /// regions.
        kept: KeptBindings,
        inner: Option<Box<ForLoopResumeState>>,
    },
}

impl ForLoopResumeState {
    /// The chained resume state of the loop nested inside this one, if any.
    pub fn inner_state(&self) -> Option<&ForLoopResumeState> {
        match self {
            ForLoopResumeState::IntRange { inner, .. }
            | ForLoopResumeState::List { inner, .. }
            | ForLoopResumeState::LazyGather { inner, .. }
            | ForLoopResumeState::CStyleLoop { inner, .. }
            | ForLoopResumeState::TryCatch { inner, .. } => inner.as_deref(),
            ForLoopResumeState::SunkPipe { .. } => None,
        }
    }

    /// The ip of the compound loop opcode this state belongs to. A loop op
    /// only consumes a state carrying its own ip, so a state destined for a
    /// sibling or nested loop is never mis-applied. `CStyleLoop` markers are
    /// positionless (their loop keeps state in locals/env) and return `None`.
    pub fn loop_ip(&self) -> Option<usize> {
        match self {
            ForLoopResumeState::IntRange { loop_ip, .. }
            | ForLoopResumeState::List { loop_ip, .. }
            | ForLoopResumeState::LazyGather { loop_ip, .. }
            | ForLoopResumeState::TryCatch { loop_ip, .. } => Some(*loop_ip),
            ForLoopResumeState::CStyleLoop { .. } | ForLoopResumeState::SunkPipe { .. } => None,
        }
    }

    /// The identity (ops pointer) of the code object holding this loop.
    /// `CStyleLoop` markers are positionless and return `None`.
    pub fn code_id(&self) -> Option<usize> {
        match self {
            ForLoopResumeState::IntRange { code_id, .. }
            | ForLoopResumeState::List { code_id, .. }
            | ForLoopResumeState::LazyGather { code_id, .. }
            | ForLoopResumeState::TryCatch { code_id, .. } => Some(*code_id),
            ForLoopResumeState::CStyleLoop { .. } | ForLoopResumeState::SunkPipe { .. } => None,
        }
    }

    /// `(code_id, ip)` of the opcode that must be re-entered to resume this
    /// state — positional loops and `TryCatch` regions report their own op,
    /// and a `CStyleLoop` marker its recorded `site`.
    pub fn resume_op_site(&self) -> (usize, usize) {
        match self {
            ForLoopResumeState::CStyleLoop { site, .. } | ForLoopResumeState::SunkPipe { site } => {
                *site
            }
            ForLoopResumeState::IntRange {
                code_id, loop_ip, ..
            }
            | ForLoopResumeState::List {
                code_id, loop_ip, ..
            }
            | ForLoopResumeState::LazyGather {
                code_id, loop_ip, ..
            }
            | ForLoopResumeState::TryCatch {
                code_id, loop_ip, ..
            } => (*code_id, *loop_ip),
        }
    }

    /// True when this state's loop is lexically nested inside the body range
    /// `[body_start, loop_end)` of a loop in code `code_id` — the only case in
    /// which an enclosing loop chains it (re-entering its current iteration to
    /// continue the nested loop). A state from a DIFFERENT code object (reached
    /// via a sub call) or outside the range is a foreign suspension the
    /// enclosing loop must NOT chain — it advances normally, exactly as it did
    /// before nested-resume chaining existed (roast advent2010-day11.t: a
    /// `take` inside a sub called from `gather for @a {...}`).
    pub fn is_lexically_nested_in(
        &self,
        code_id: usize,
        body_start: usize,
        loop_end: usize,
    ) -> bool {
        self.nested_loop_site(code_id)
            .is_some_and(|lip| lip >= body_start && lip < loop_end)
    }

    /// The ip of the loop op that re-enters this state, when that op lives in
    /// code `code_id`: a positional loop's or `TryCatch` region's own op, or
    /// a `CStyleLoop` marker's recorded `site`. An enclosing loop resumes its
    /// current iteration at this op, so a `take` inside a `while`/`loop`
    /// nested in a `for` body continues that inner loop instead of the `for`
    /// advancing past it (#21698). A `SunkPipe` is not a nested loop.
    pub fn nested_loop_site(&self, code_id: usize) -> Option<usize> {
        match self {
            ForLoopResumeState::SunkPipe { .. } => None,
            _ => {
                let (cid, ip) = self.resume_op_site();
                (cid == code_id).then_some(ip)
            }
        }
    }
}

/// Pre-compiled fast-path body for a closure sequence generator: the compiled
/// code plus its associated compiled functions.
/// How many trailing elements a sequence generator or endpoint closure takes
/// per call: Raku's `.count` of the closure, read once per sequence.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SeqClosureCount {
    /// The last `n` elements (`-> $a, $b { ... }` takes 2).
    Fixed(usize),
    /// Every element so far (a slurpy: `{ @_ }`, `-> *@h { ... }`).
    All,
}

/// How a sequence generator is called, decided once per sequence.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SeqGeneratorShape {
    /// A closure, called through the value-call path with at most `count`
    /// trailing elements.
    Closure(SeqClosureCount),
    /// A named routine called by name with exactly `n` trailing elements.
    RoutineFixed(usize),
    /// A named routine with a slurpy: every element, `Nil`-padded up to
    /// `min_arity`.
    RoutineSlurpy { min_arity: usize },
}

/// State for a lazy closure-based sequence (`1, 1, * + * ... *`).
///
/// Unlike `SequenceSpec` (arithmetic/geometric, computed without VM context),
/// a closure generator must re-invoke user code to produce each next element,
/// so its state is kept here and extended on demand via the VM.
#[derive(Clone)]
pub struct ClosureSeqState {
    /// The generator closure (`Value::Sub` or `Value::Routine`).
    pub generator: Value,
    /// How the generator is called (decided once per sequence).
    pub generator_shape: SeqGeneratorShape,
    /// A value endpoint retained when a finite closure sequence is deferred.
    /// `None` is an unbounded `... *` sequence.
    pub endpoint: Option<Value>,
    /// Do not include `endpoint` in the generated sequence (`...^`).
    pub exclude_endpoint: bool,
    /// Values following a list/range endpoint. They become visible only once
    /// the endpoint has been reached.
    pub post_endpoint: Vec<Value>,
    /// Set once the generator signals termination (`last`/error) so we stop pulling.
    pub finished: bool,
    /// A built-in (non-closure) term generator resumed past the eager prefix
    /// of a finite sequence (`1 ... 20000`); `generator` is unused then.
    pub native: Option<Box<seq_gen::SeqGen>>,
}

/// Saved VM state for a suspended gather coroutine.
/// When `take` is encountered during gather body execution, the VM state
/// is captured here so execution can resume later for more elements.
#[derive(Debug, Clone)]
pub struct GatherCoroutineState {
    pub ip: usize,
    pub locals: Vec<Value>,
    pub stack: Vec<Value>,
    /// Given scopes opened by the suspended body, relative to the puller's
    /// scope stack. They are reinstalled after restoring the body locals.
    pub inline_given_scopes: Vec<InlineGivenScope>,
    pub env: Env,
    pub finished: bool,
    /// True once the body has run and suspended at least once. The resume
    /// check must use this, NOT `ip > 0`: a body that is a single compound
    /// loop op (`gather { loop { take ... } }`) suspends with `ip == 0` and
    /// its position in `for_loop_resume`, and re-running it from scratch
    /// instead of resuming double-applies the body's side effects on
    /// cell-promoted captured lexicals.
    pub started: bool,
    /// Unique state-variable scope for this gather instance (from
    /// `next_instance_id()` at `MakeGather` time). Each evaluation of a
    /// `gather` expression is a fresh block clone, so its `state` variables
    /// must not collide with a sibling gather's — the bodies are compiled
    /// separately (ip restarts at 0), so the compile-time `@ip` key suffix
    /// alone cannot distinguish them. Installed as `state_scope_id` while
    /// the body runs. 0 = no scope (pre-existing coroutine states).
    pub state_scope_id: u64,
    /// Saved for-loop iteration state when suspended inside a for loop.
    pub for_loop_resume: Option<ForLoopResumeState>,
    /// While the body is running, the index of its take collector on the
    /// interpreter's gather-items stack. A pull that re-enters the SAME
    /// gather from inside its own body (`my \S := gather { S.iterator ... }`)
    /// reads the elements taken so far from that collector instead of
    /// restarting the body. `None` while suspended or finished.
    pub running_collector: Option<usize>,
    /// The frames of the routines the body was in when it suspended inside
    /// one of them (#23779), innermost first. The next pull runs the body's
    /// call op again and each callee rebuilds its frame from here.
    pub parked_calls: Vec<ParkedFrame>,
    /// The routine tables of the regions of the body it suspended in.
    pub registries: Vec<SuspendedRegistry>,
    /// What the dynamic variables of the loop bodies it suspended in hide.
    pub loop_scopes: Vec<SuspendedLoopScope>,
    /// What `temp` and `let` of the body have saved: its end restores it.
    pub let_saves: Vec<LetSaveEntry>,
    /// The dynamic variables declared in the body itself, outside its blocks
    /// and loops: those of a later puller do not replace them.
    pub own_dynamics: Vec<Symbol>,
    /// What the body died with after its last `take` had satisfied the pull
    /// (`CATCH { default { take 7; .rethrow } }`): the next pull raises it.
    /// Copies of the list share it, and the first pull that asks gets it.
    pub dies_with: Option<Arc<Mutex<Option<RuntimeError>>>>,
}

/// Lazy `WALK(method)` invocation state. `$obj.WALK("foo")()` walks the MRO
/// calling each level's own `foo` ONE AT A TIME as the result list is pulled
/// (Rakudo: the calls are lazy — `for WALK("foo")() { ... }` invokes the Nth
/// candidate on the Nth iteration). `targets` holds the resolved per-level
/// candidates (`"C|Owner"` / `"R|Owner"` tags); `idx` is the next to invoke.
#[derive(Debug, Clone)]
pub struct WalkPendingState {
    pub receiver_class: String,
    pub method_name: String,
    pub targets: Vec<String>,
    pub args: Vec<Value>,
    pub invocant: Value,
    pub attributes: AttrMap,
    pub quiet: bool,
    pub idx: usize,
}

pub struct LazyList {
    pub env: Env,
    /// The frame record (`self`, `?CLASS`, `?ROLE`) of the method a `gather`
    /// was evaluated in: pulling the list, however late, runs the body under it
    /// (ADR-14843).
    pub fixtures: Option<crate::value::frame_fixtures::FrameFixtures>,
    /// Where a `gather` was written ([`GatherOrigin`]); `None` for every
    /// other kind of lazy list and for an `EVAL`-built gather.
    pub origin: Option<GatherOrigin>,
    pub cache: Mutex<Option<Vec<Value>>>,
    /// The sequence generator's OWN trailing history, kept separate from
    /// `cache`, the user-visible prefix: `generation_state` always holds the
    /// values the generator itself produced, so a self-referential extension
    /// (`SequenceSpec::{Arithmetic,GeometricRat,..}` computing the next term
    /// from the previous one, or a closure-seq generator reading its own
    /// trailing history) computes from the real prior elements. (An `@`
    /// array's element store lands in its own `ArrayData`, never in this
    /// list: `my @a = 1,2,4...Inf; @a[2]=99; @a[3]` is still `8`, ADR-19760.)
    /// Grows in lockstep with `cache` (same length at every extension
    /// step). `None` for
    /// every LazyList kind that does not derive its next elements from its
    /// own prior elements (gather coroutine, map/grep pipe, cat-pull,
    /// WALK-pending, scan -- those already keep their generator state in
    /// their own dedicated spec).
    pub generation_state: Mutex<Option<Vec<Value>>>,
    /// Pre-compiled bytecode for the gather body (used by VM-native forcing).
    pub compiled_code: Option<Arc<CompiledCode>>,
    /// Compiled functions associated with the compiled code.
    pub compiled_fns: Option<Arc<CompiledFns>>,
    /// Known element count for combinatorial lazy sequences (e.g. n! for permutations).
    /// When set, numeric coercion uses this value instead of materializing all elements.
    pub elems_count: Option<Value>,
    /// Scan (triangle reduce) specification for lazy on-demand computation.
    pub scan_spec: Option<Mutex<ScanSpec>>,
    /// Sequence specification for infinite arithmetic/geometric sequences.
    /// When present, more elements can be generated on demand beyond the cache.
    pub sequence_spec: Option<SequenceSpec>,
    /// Suspended coroutine state for lazy gather/take.
    /// When present, the gather body can be resumed from where `take` paused it.
    pub coroutine: Option<Mutex<GatherCoroutineState>>,
    /// Lazy `map`/`grep` pipeline stage. When present, elements are produced by
    /// pulling from `lazy_pipe.source` and applying the stage's callback on
    /// demand, so `(1..Inf).map(...)`/`.grep(...)` stay truly lazy instead of
    /// materializing the (possibly infinite) source.
    pub lazy_pipe: Option<Mutex<MapGrepSpec>>,
    /// Infinite closure-based sequence generator (`1, 1, * + * ... *`).
    /// When present, more elements are produced on demand by re-invoking the
    /// generator closure over the growing element history.
    pub closure_seq: Option<Mutex<ClosureSeqState>>,
    /// Lazy `WALK(method)()` candidate-invocation state (see `WalkPendingState`):
    /// each pull invokes the next MRO-level candidate.
    pub walk_pending: Option<Mutex<WalkPendingState>>,
    /// Lazy `IO::CatHandle.lines` / `.handles` generator (see `CatPullSpec`):
    /// each pull reads the next line / handle from the live cat instance.
    pub cat_pull: Option<Mutex<CatPullSpec>>,
    /// Coerced via `.List` (so `.WHAT` is `List`, not the default `Seq`).
    /// Typed field (was the `__mutsu_lazylist_list_context` env marker).
    pub list_context: bool,
    /// `.hyper` / `.race` of a lazy sequence (#13918): the sequence stays a
    /// lazy pull and reports `HyperSeq` / `RaceSeq`. The work is not batched
    /// across threads, as for the settled `HyperSeq`.
    pub hyper_kind: HyperKind,
    /// The `:batch` / `:degree` given to that `.hyper` / `.race`, for `.configuration`.
    pub hyper_config: Option<(Option<i64>, Option<i64>)>,
    /// Set by `.cache` on a genuinely-lazy list: the result is a cached,
    /// re-iterable view, so sinking it is a no-op (it must NOT drain the
    /// underlying source). A bare lazy Seq sunk still drains; only the
    /// `.cache`-returned view carries this flag. Typed field (was the
    /// `__mutsu_lazylist_cached_no_sink` env marker).
    pub cached_no_sink: bool,
    /// Set by a plain `$s = SEQ` (or `my $s = SEQ`) scalar assignment
    /// (`vm_var_assign_set_local.rs`): from that point on, discarding this
    /// value in sink context — even a bare `$s;`, or this same value
    /// flowing back out through a routine/closure return whose caller
    /// discards ITS result — must not force/drain the underlying `gather`
    /// (raku's `sink` never forces an itemized Scalar; only a genuinely
    /// un-itemized bare Seq gets drained for side effects). Mirrors
    /// `cached_no_sink`'s exemption in `SinkPop` sink-forcing,
    /// but is orthogonal to it (a `.cache` view and an itemized scalar are
    /// different reasons to skip the same forcing).
    pub itemized: bool,
    /// For the `.clone` of a lazy closure-sequence array: the list it was cloned
    /// from. Rakudo's `Array.clone` shares the reifier, so the elements either
    /// array generates past the clone point are the same values in both; the
    /// clone pulls its generated tail from this list instead of running the
    /// generator a second time (`Interpreter::fill_closure_sequence`).
    pub generator_origin: Option<crate::gc::Gc<LazyList>>,
    /// Set once a pull has reached the end of this list's source: every
    /// element is in `cache` and no generator can produce another. Rakudo's
    /// `List.is-lazy` answers `False` from then on, whatever made the list
    /// lazy (its `$!todo` is dropped once fully reified, #17908), so a
    /// `lazy`-marked or pipe-backed list stops being lazy here. Never set for
    /// an infinite generator, which no pull exhausts.
    pub exhausted: std::sync::atomic::AtomicBool,
}

/// See [`LazyList::hyper_kind`].
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum HyperKind {
    #[default]
    Plain,
    Hyper,
    Race,
}

/// Placeholder string rendered for a genuinely-lazy list under
/// gist/Str/Stringy/raku/perl, matching Rakudo: `...` for `.Str` and
/// `.Stringy`, `[...]` for a list
/// held in `@` array context, `(...)` for a bare Seq.
pub fn lazy_list_placeholder(method: &str, array_context: bool) -> String {
    if matches!(method, "Str" | "Stringy") {
        "...".to_string()
    } else if array_context {
        "[...]".to_string()
    } else {
        "(...)".to_string()
    }
}

// --- LazyThunkData: deferred evaluation with caching ---

#[derive(Debug)]
pub struct LazyThunkData {
    /// The block/sub to evaluate when the thunk is forced.
    pub thunk: Value,
    /// Cached result: None means not yet evaluated.
    pub cache: Mutex<Option<Value>>,
}

// --- SharedPromise: thread-safe promise state ---

/// A callback registered via `SharedPromise::on_resolve` while the promise
/// was still `Planned`. Invoked with (status, result, output, stderr) once
/// the promise resolves. Boxed so `.then`/`.andthen`/`.orelse` chains can
/// queue heterogeneous closures.
pub type PromiseWaiter = Box<dyn FnOnce(String, Value, String, String) + Send>;

struct PromiseState {
    /// This promise's `.WHICH` identity — a never-reused id rather than the
    /// allocation address, which two dead temporaries could share. See
    /// [`which_id::WhichId`].
    which_id: which_id::WhichId,
    status: String, // "Planned", "Kept", "Broken"
    result: Value,
    output: String, // captured stdout from thread
    stderr_output: String,
    class_name: Symbol, // "Promise" or subclass name
    /// Callbacks queued by `.then`/`.andthen`/`.orelse` while `Planned`,
    /// drained and run **in registration order** by whichever `keep`/
    /// `break_with` call resolves this promise. See `on_resolve` for why:
    /// without a shared, ordered queue, each combinator call on an
    /// unresolved promise used to spawn its own OS thread that raced the
    /// others to wake from the same `Condvar::notify_all`, so sibling
    /// callbacks (e.g. an independent `.then` alongside an `.andthen`
    /// chain, both registered on the same promise) had no ordering
    /// guarantee and could run in either order depending on OS scheduling
    /// — observable as an intermittent CI-only failure under load
    /// (S17-promise/then.t "simple keep"/"simple break").
    /// Each entry is the callback plus, when the callback's effect is a
    /// reaction of a supply block, that block's serialize group. The group is
    /// what lets `dispatch_waiters` order these reactions by resolution order
    /// rather than by pooled-worker wake-up luck -- see `SupplyTicket`.
    ///
    /// An `await` parked on this promise is a subscriber too (ADR-0105 D2):
    /// a [`promise_wake::Subscriber::Wake`] entry holding the awaiter's wake
    /// ticket, so a user scheduler dispatches it in registration order along
    /// with the callbacks.
    waiters: Vec<promise_wake::Subscriber>,
    /// Wake tickets handed to awaiters that parked while `Planned`; the next
    /// awaiter gets this one (ADR-0105 D2).
    wake_next: u64,
    /// Awaiters holding a ticket below this may resume. Resolving does not
    /// wake anyone by itself: the built-in path grants every ticket at the
    /// keeper's next yield, a user scheduler grants them one at a time from
    /// the task it was cued with.
    wake_granted: u64,
    /// ADR-0105 D3: awaiters holding a ticket below this have reached their
    /// next blocking point (or finished their task) after resuming, which is
    /// what the user-scheduler dispatch that woke them waits for.
    wake_resumed: u64,
    /// Whether the grant came from a user scheduler's dispatch, so the woken
    /// awaiter owes it a rendezvous (ADR-0105 D3).
    wake_rendezvous: bool,
    /// The pool worker that resolved this promise and its yield epoch at the
    /// time; an `await` arriving before that worker yields again waits for
    /// the yield (ADR-0105 D2, #10016). `None` for a resolution off the pool.
    keeper: Option<crate::scheduler_host::KeeperMark>,
    /// Set when the resolving worker yielded after a late `await` deferred
    /// onto it: the condition such an awaiter parks on.
    keeper_yielded: bool,
    /// Has a `Promise::Vow` been taken for this promise? Rakudo's
    /// `Promise.vow`, `Promise.keep` and `Promise.break` all consume the
    /// single available vow: the first of them to run sets this, and every
    /// later one throws `X::Promise::Vowed`. Only the returned `Vow` object
    /// (and mutsu's own internal resolution paths, which bypass the
    /// user-facing methods) may resolve a vowed promise afterwards.
    vow_taken: bool,
    /// Whether this promise was a `start` expression whose value was sunk.
    /// Raku reports a failure from that shape when the promise is destroyed,
    /// but not from an explicitly retained `Promise`.
    report_unhandled: bool,
    /// Whether user code observed this promise's result or status. An
    /// observed Broken promise belongs to its observer and must not also emit
    /// the sink-context diagnostic at destruction time.
    observed: bool,
    /// Guards the diagnostic against both the GC finalizer and Rust `Drop`
    /// seeing the same promise death.
    unhandled_reported: bool,
    /// The mutsu thread that ran the scheduled code, used in the diagnostic
    /// printed for an unobserved Broken promise.
    thread_id: i64,
    /// The *user* scheduler this promise is bound to (ADR-0105 D1): the
    /// `:scheduler` it was constructed with, or the user-defined
    /// `$*SCHEDULER` in effect at construction. `None` means a built-in
    /// scheduler, which mutsu drives natively (deadline heap / worker pool)
    /// rather than through a `.cue` call.
    scheduler: Option<Value>,
    /// The dynamic variables `nqp::bindattr($p, Promise, '$!dynamic_context',
    /// nqp::ctx)` gave this promise: a Hash from name to container. Code whose
    /// `$*PROMISE` is this promise finds them behind its own.
    dynamic_scope: Option<Value>,
    /// Whether the result is handed out without the container it came in, as
    /// `Supply.Promise` does with the last value emitted.
    bare_result: bool,
}

#[derive(Debug, Clone)]
pub struct SharedPromise {
    inner: crate::gc::Gc<(Mutex<PromiseState>, Condvar)>,
}

// --- SharedChannel: thread-safe channel ---

#[derive(Debug)]
struct ChannelState {
    /// This channel's `.WHICH` identity — see the `PromiseState` twin.
    which_id: which_id::WhichId,
    queue: std::collections::VecDeque<Value>,
    send_closed: bool,
    drained_closed: bool,
    failure: Option<Value>,
    closed_promise: SharedPromise,
    /// The taps of this channel's `Supply` views, each a competing consumer of
    /// `queue` (see `SharedChannel::attach_tap`). A value leaves the queue for
    /// exactly one consumer -- a tap, a `receive`/`poll`, or a react `whenever`
    /// draining the queue -- never for several.
    taps: Vec<ChannelTap>,
    next_tap_id: u64,
    /// Drive-loop wakers to poke on every send/close/fail, so a react
    /// polling this channel wakes immediately instead of on its poll cap.
    wakers: Vec<crate::value::waker::ReactWaker>,
}

/// One tap of a `Channel.Supply`: the emitter of the on-demand supply that
/// tap started, and the callable a send notification invokes for it
/// (ADR-21863). Each notification makes the tap poll the queue once, on the
/// scheduler the tap started under.
#[derive(Debug, Clone)]
struct ChannelTap {
    id: u64,
    emitter: Value,
    /// Invoked (with `True`) on the notifying thread once per send, close or
    /// fail: polls inline for a `CurrentThreadScheduler` tap, forwards to the
    /// tap's drain worker or its scheduler's `.cue` otherwise. `None` until
    /// the producer has built it.
    notifier: Option<Value>,
    /// The thread whose `.tap` call attached it.
    thread: std::thread::ThreadId,
    /// Set once that `.tap` call has registered its callback
    /// (`SharedChannel::mark_taps_ready_since`).
    ready: bool,
}

#[derive(Debug, Clone)]
pub struct SharedChannel {
    inner: crate::gc::Gc<(Mutex<ChannelState>, Condvar)>,
}

// Compile-time assertions that Value is Send + Sync
const _: fn() = || {
    fn assert_send_sync<T: Send + Sync>() {}
    assert_send_sync::<Value>();
};

#[cfg(test)]
mod value_size_guard {
    use super::*;
    #[test]
    fn value_stays_small() {
        // Since the 3b-1 step-B representation flip, `Value` is one NaN-boxed
        // 8-byte word (`NanBox`); `Option<Value>` keeps the same size via the
        // NonZeroU64 niche. Guard against layout regressions.
        let sz = std::mem::size_of::<Value>();
        assert!(sz <= 8, "size_of::<Value>() = {sz}, expected <= 8");
        assert_eq!(std::mem::size_of::<Option<Value>>(), sz);
    }
}

#[cfg(test)]
mod hash_chokepoint_tests {
    use super::*;

    #[test]
    fn insert_through_replaces_bare_entry() {
        let mut map = ValueMap::default();
        map.insert("a".to_string(), Value::Int(1));
        Value::hash_insert_through(&mut map, "a".to_string(), Value::Int(2));
        assert_eq!(
            map.get("a")
                .cloned()
                .map(Value::deitemize_element)
                .and_then(|value| value.as_int()),
            Some(2)
        );
    }

    #[test]
    fn insert_through_creates_missing_entry() {
        let mut map = ValueMap::default();
        Value::hash_insert_through(&mut map, "b".to_string(), Value::Int(7));
        assert_eq!(
            map.get("b")
                .cloned()
                .map(Value::deitemize_element)
                .and_then(|value| value.as_int()),
            Some(7)
        );
    }

    #[test]
    fn insert_through_writes_through_container_ref_cell() {
        // A `:=`-bound element holds a shared `ContainerRef` cell; a later
        // assignment to the key must write *through* the cell (preserving the
        // binding), not replace the entry with a bare value.
        let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(Value::Int(1)));
        let mut map = ValueMap::default();
        map.insert("k".to_string(), Value::ContainerRef(cell.clone()));
        Value::hash_insert_through(&mut map, "k".to_string(), Value::Int(99));
        // The entry is still the same cell (binding preserved)...
        assert!(matches!(
            map.get("k").map(Value::view),
            Some(ValueView::ContainerRef(_))
        ));
        // ...and the alias observes the new value through the cell.
        assert_eq!(cell.lock().unwrap().as_int(), Some(99));
    }
}

#[cfg(test)]
mod light_bindable_param_name_tests {
    use super::is_light_bindable_param_name;

    /// The admitted set is exactly "bare identifier": what a pointy block's
    /// parameter (`-> $a { … }`, stored sigil-less as `"a"`) looks like.
    #[test]
    fn a_bare_identifier_is_light_bindable() {
        for name in ["a", "cb", "x1", "some_name", "Ω"] {
            assert!(
                is_light_bindable_param_name(name),
                "{name:?} is a bare identifier and must be light-bindable"
            );
        }
    }

    /// Every rejected shape reaches a general-binder branch the light bind does
    /// not reproduce — see `ParamNameSyms::light_bindable` for which one.
    #[test]
    fn every_other_spelling_is_refused() {
        for name in [
            // positional and named placeholders
            "^a",
            "@^a",
            "%^a",
            "&^a",
            ":a",
            "@:a",
            "%:a",
            // sigils that do not bind an itemized scalar
            "@x",
            "%x",
            "&x",
            "\\x",
            "$x",
            // the topic, the legacy aggregates, the invocant
            "_",
            "@_",
            "%_",
            "self",
            // synthetic names (the `supply` block emitter) and attributives
            "__mutsu_supply_emitter_0",
            "!attr",
            ".attr",
            "*dyn",
            "",
        ] {
            assert!(
                !is_light_bindable_param_name(name),
                "{name:?} must not be light-bindable"
            );
        }
    }
}

/// Record `name` (a variable's name; a bare one is a `$` scalar) as the
/// declared name of the variable whose container `cell` is, unless it already
/// has one: `.VAR.name` through any alias of the container reports it (#11196).
// Cost: O(1).
pub fn name_container_cell(cell: &Value, name: &str) {
    if let ValueView::ContainerRef(c) = cell.view()
        && c.descriptor_name().is_none()
        && !name.is_empty()
        && !name.starts_with("__")
    {
        let sigiled = if name.starts_with(['$', '@', '%', '&']) {
            crate::symbol::Symbol::intern(name)
        } else if name.len() < 63 {
            // A stack buffer: this runs once per captured container.
            let mut buf = [0u8; 64];
            buf[0] = b'$';
            buf[1..=name.len()].copy_from_slice(name.as_bytes());
            // `$` + a `&str` is valid UTF-8.
            crate::symbol::Symbol::intern(std::str::from_utf8(&buf[..=name.len()]).unwrap_or("$"))
        } else {
            crate::symbol::Symbol::intern(&format!("${name}"))
        };
        c.name_once(sigiled);
    }
}
