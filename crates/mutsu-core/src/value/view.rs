//! 3b-0 API wall: representation-independent access to `Value`.
//!
//! `ValueView<'a>` is an exhaustive borrowed mirror of the `Value` enum. Code
//! outside `src/value/` must match on `v.view()` (or use the `as_*`/`with_*`
//! accessors below) instead of naming `Value::` variants directly, so that the
//! NaN-boxing representation switch (layer 3b-1) only has to change this
//! module's internals. Design + migration recipe:
//! [docs/nanbox-3b0-api-wall.md](../../docs/nanbox-3b0-api-wall.md).
//!
//! Payload shape rules (why each field is by-value vs by-reference) are
//! derived from what a NaN-boxed representation can reconstruct — see the
//! design doc §2. Deliberately NOT `Copy`/`Clone`: re-obtain a fresh view via
//! `v.view()` (free), so the smart-pointer reference fields can later become
//! non-Copy guard types without breaking call sites.

use super::*;

/// Borrowed, representation-independent view of a [`Value`].
///
/// Variant names and payload orders mirror `Value` one-to-one so migration is
/// mechanical: `match v { Value::X(..) => ... }` becomes
/// `match v.view() { ValueView::X(..) => ... }`.
#[allow(private_interfaces)]
#[derive(Debug)]
pub enum ValueView<'a> {
    Int(i64),
    BigInt(ArcRef<'a, NumBigInt>),
    Num(f64),
    Str(ArcRef<'a, super::StrBody>),
    Bool(bool),
    Range(i64, i64),
    RangeExcl(i64, i64),
    RangeExclStart(i64, i64),
    RangeExclBoth(i64, i64),
    GenericRange {
        start: &'a Arc<Value>,
        end: &'a Arc<Value>,
        excl_start: bool,
        excl_end: bool,
    },
    Array(GcRef<'a, ArrayData>, ArrayKind),
    BufStorage(GcRef<'a, BufData>),
    Hash(GcRef<'a, HashData>),
    Rat(i64, i64),
    FatRat(i64, i64),
    BigRat(&'a NumBigInt, &'a NumBigInt),
    Complex(f64, f64),
    Set(GcRef<'a, SetData>, bool),
    Bag(GcRef<'a, BagData>, bool),
    Mix(GcRef<'a, MixData>, bool),
    Package(Symbol),
    Routine {
        package: Symbol,
        name: Symbol,
        is_regex: bool,
        captured_regex: Option<&'a Arc<Value>>,
    },
    Pair(&'a String, &'a Value),
    ValuePair(&'a Value, &'a Value),
    Enum {
        enum_type: Symbol,
        key: Symbol,
        value: &'a EnumValue,
        index: usize,
    },
    Regex(ArcRef<'a, String>),
    RegexWithAdverbs(&'a RegexAdverbs),
    Sub(GcRef<'a, SubData>),
    WeakSub(WeakGcRef<'a, SubData>),
    Instance {
        class_name: Symbol,
        attributes: GcRef<'a, InstanceAttrs>,
        id: u64,
    },
    Junction {
        kind: JunctionKind,
        values: ArcRef<'a, Vec<Value>>,
    },
    Seq(ArcRef<'a, SeqBody>),
    HyperSeq(ArcRef<'a, SeqBody>),
    RaceSeq(ArcRef<'a, SeqBody>),
    Slip(super::SlipItems<'a>),
    LazyList(GcRef<'a, LazyList>),
    Version {
        parts: &'a Vec<VersionPart>,
        plus: bool,
        minus: bool,
        /// Source spelling of the parts (see `ValueRepr::Version::text`).
        text: Option<&'a str>,
    },
    Promise(RefGuard<'a, SharedPromise>),
    Channel(RefGuard<'a, SharedChannel>),
    Nil,
    Whatever,
    HyperWhatever,
    Mixin(
        &'a Arc<Value>,
        &'a crate::gc::Gc<crate::value::MixinOverrides>,
    ),
    Capture {
        positional: &'a Vec<Value>,
        named: &'a ValueMap,
    },
    /// See [`ValueRepr::VarRef`]: a transient argument wrapper carrying the name
    /// of the variable the value was read from.
    VarRef {
        name: Symbol,
        value: &'a Value,
        index: Option<u32>,
    },
    Uni(&'a UniData),
    RakuAst(&'a crate::rakuast::RakuAstNode),
    Proxy {
        fetcher: &'a Value,
        storer: &'a Value,
        subclass: &'a Option<(Symbol, ProxySubclassAttrs)>,
        decontainerized: bool,
        var_object: bool,
    },
    ParametricRole {
        base_name: Symbol,
        type_args: &'a Vec<Value>,
    },
    CustomType(&'a CustomTypeData),
    CustomTypeInstance(&'a CustomTypeInstanceData),
    Scalar(&'a Value),
    ContainerRef(GcRef<'a, crate::value::ContainerCell>),
    ContainerView(GcRef<'a, crate::value::ContainerCell>),
    LazyThunk(ArcRef<'a, LazyThunkData>),
    HashEntryRef {
        root: &'a crate::value::EntryRoot,
        path: &'a Vec<crate::value::EntryStep>,
        eager: bool,
    },
}

impl Value {
    /// Decode this value into a borrowed `ValueView`. While `Value` is the
    /// enum this is a zero-cost re-borrow; post NaN-boxing it becomes the tag
    /// decode. Always cheap — call it freshly wherever a view is needed.
    #[inline]
    pub fn view(&self) -> ValueView<'_> {
        self.0.view()
    }

    // ---- representation-independent scalar constructors ----

    /// True boolean constant (a tag constant).
    pub const TRUE: Value = Value(NanBox::TRUE);
    /// False boolean constant (a tag constant).
    pub const FALSE: Value = Value(NanBox::FALSE);
    /// Nil constant (a tag constant).
    pub const NIL: Value = Value::Nil;

    /// Construct an integer value.
    #[inline]
    pub fn int(n: i64) -> Self {
        Value::Int(n)
    }

    /// Construct a floating-point value.
    #[inline]
    pub fn num(f: f64) -> Self {
        Value::Num(f)
    }

    /// Construct a boolean value.
    #[inline]
    pub fn truth(b: bool) -> Self {
        Value::Bool(b)
    }

    /// Construct an array value from an existing backing store and kind
    /// (the wall-side pairing of [`Value::into_array`]).
    #[inline]
    pub fn array_with_kind(items: Gc<ArrayData>, kind: ArrayKind) -> Self {
        // A node with an unreified lazy tail is a lazy array whichever handle
        // rebuilds it (ADR-19760): the `Lazy` kind keeps it off every lane
        // that reads `items` as the whole array.
        let kind = match kind {
            ArrayKind::Array | ArrayKind::ItemArray if items.is_lazy() => ArrayKind::Lazy,
            kind => kind,
        };
        Value::Array(items, kind)
    }

    /// Construct a `Seq` value from an element vector (the `Seq` sibling of
    /// the existing `Value::slip` constructor). Already reified.
    #[inline]
    pub fn seq(items: Vec<Value>) -> Self {
        Value::Seq(SeqBody::reified(items))
    }

    /// Construct a `Seq` whose elements are live containers produced from a
    /// mutable Array/Hash. Positional indexing must keep those cells intact.
    #[inline]
    pub fn seq_element_containers(items: Vec<Value>) -> Self {
        Value::Seq(SeqBody::reified_with_element_containers(items, true))
    }

    /// Construct a `Seq` value from a not-yet-reified source (`Seq.new($iter)`,
    /// `IO::Handle.lines`, or a pre-consumed `Seq.new()` when `source` is
    /// [`SeqSource::Taken`]).
    #[inline]
    pub fn seq_deferred(source: SeqSource) -> Self {
        Value::Seq(SeqBody::deferred(source))
    }

    /// A lazy Seq over a pure list iterator ([`crate::value::ListGen`]).
    /// `element_containers` marks one that hands out a mutable Array's own
    /// element containers (see [`Value::seq_element_containers`]).
    #[inline]
    /// [`Value::seq`] over the values of a collection that has no element
    /// containers: a `Map`, a bare-valued hash (#19839).
    // Cost: O(1).
    pub fn seq_bare_values(items: Vec<Value>) -> Self {
        Value::Seq(SeqBody::reified_bare_values(items))
    }

    /// [`Value::seq_list_gen`] over the values of a collection that has no
    /// element containers: a `Map`, a bare-valued hash (#19839).
    // Cost: O(1).
    pub fn seq_list_gen_bare_values(list: crate::value::ListGen) -> Self {
        Self::seq_deferred_bare_values(SeqSource::Pure(crate::value::PureCursor::List(list)))
    }

    /// [`Value::seq_deferred`] over a source that produces values, not
    /// containers: the pieces of a string.
    // Cost: O(1).
    pub fn seq_deferred_bare_values(source: SeqSource) -> Self {
        Value::Seq(SeqBody::deferred_bare_values(source))
    }

    pub fn seq_list_gen(list: crate::value::ListGen, element_containers: bool) -> Self {
        Value::Seq(SeqBody::deferred_with_element_containers(
            SeqSource::Pure(crate::value::PureCursor::List(list)),
            element_containers,
        ))
    }

    /// Construct a `HyperSeq` value from an element vector. Already reified.
    #[inline]
    pub fn hyper_seq(items: Vec<Value>) -> Self {
        Value::HyperSeq(SeqBody::reified(items))
    }

    /// Construct a `RaceSeq` value from an element vector. Already reified.
    #[inline]
    pub fn race_seq(items: Vec<Value>) -> Self {
        Value::RaceSeq(SeqBody::reified(items))
    }

    /// Whatever (`*`) constant (post-box: a tag constant).
    pub const WHATEVER: Value = Value::Whatever;
    /// HyperWhatever (`**`) constant (post-box: a tag constant).
    pub const HYPER_WHATEVER: Value = Value::HyperWhatever;

    // Representation-independent mirrors of the remaining variant
    // constructors, added for the 3b-0 call-site migration. Raw payload
    // pass-throughs: no normalization (unlike e.g. `make_rat`).

    /// Construct a `Str` from an existing shared string.
    #[inline]
    pub fn str_arc(s: Arc<super::StrBody>) -> Self {
        Value::Str(s)
    }

    /// Construct a `BigInt` from an existing shared bigint.
    #[inline]
    pub fn bigint_arc(n: Arc<NumBigInt>) -> Self {
        Value::BigInt(n)
    }

    /// Construct a `Package` type object.
    #[inline]
    pub fn package(sym: Symbol) -> Self {
        Value::Package(sym)
    }

    /// Construct a `Routine` stub value.
    #[inline]
    pub fn routine_parts(package: Symbol, name: Symbol, is_regex: bool) -> Self {
        Value::from_repr(ValueRepr::Routine {
            package,
            name,
            is_regex,
            captured_regex: None,
        })
    }

    /// Construct a `Routine` stub for a `my token`/`rule` reference (`&NAME`)
    /// that carries a direct pointer to the specific declaration it resolved
    /// to at the moment of reference — see `ValueRepr::Routine::captured_regex`'s
    /// doc comment (#8680).
    #[inline]
    pub fn routine_token_capture(
        package: Symbol,
        name: Symbol,
        captured_regex: Arc<Value>,
    ) -> Self {
        Value::from_repr(ValueRepr::Routine {
            package,
            name,
            is_regex: true,
            captured_regex: Some(captured_regex),
        })
    }

    /// Construct a `Pair` with a string key.
    #[inline]
    pub fn pair(key: String, val: Value) -> Self {
        Value::Pair(key, val)
    }

    /// Construct a `ValuePair` (a pair with a non-string key).
    #[inline]
    pub fn value_pair(key: Value, val: Value) -> Self {
        Value::ValuePair(key, val)
    }

    /// Construct a Pair yielded by a mutable QuantHash's `.pairs`. `source` is
    /// the QuantHash's container (a `ContainerRef`), private lvalue metadata:
    /// reads remain an ordinary Pair value, while `.value =` stores the
    /// updated QuantHash into that container (including zero-removal).
    // Cost: O(1).
    pub fn quanthash_weight_pair(key: Value, val: Value, source: Value) -> Self {
        Value::from_repr(ValueRepr::ValuePair(crate::gc::Gc::new(PairData {
            key: PairKey::Value(key),
            value: val,
            source: Some(source),
            which_id: Default::default(),
        })))
    }

    /// Identity of a Pair / ValuePair node, for the renderers' cycle detection
    /// (`$a = 1 => $a` keeps `$a`'s container as the value, closing a cycle).
    // Cost: O(1).
    pub fn pair_identity(&self) -> Option<usize> {
        match self.clone().into_repr() {
            ValueRepr::Pair(data) | ValueRepr::ValuePair(data) => {
                Some(crate::gc::Gc::as_ptr(&data) as usize)
            }
            _ => None,
        }
    }

    /// Return the container of the mutable QuantHash a `.pairs` result writes
    /// through.
    // Cost: O(1).
    pub fn quanthash_weight_source(&self) -> Option<Value> {
        match self.clone().into_repr() {
            ValueRepr::Pair(data) | ValueRepr::ValuePair(data) => data.source.clone(),
            _ => None,
        }
    }

    /// Construct a `Sub` value from its shared payload.
    #[inline]
    pub fn sub_value(data: crate::gc::Gc<SubData>) -> Self {
        Value::Sub(data)
    }

    /// Construct a `WeakSub` value.
    #[inline]
    pub fn weak_sub(w: crate::gc::WeakGc<SubData>) -> Self {
        Value::WeakSub(w)
    }

    /// Construct a `Scalar` (itemized) wrapper.
    #[inline]
    pub fn scalar(inner: Value) -> Self {
        Value::Scalar(Box::new(inner))
    }

    /// Construct a `ContainerRef` cell value from an existing cell.
    #[inline]
    pub fn container_ref(cell: Gc<crate::value::ContainerCell>) -> Self {
        Value::ContainerRef(cell)
    }

    /// What an element `BIND-POS`/`BIND-KEY`-bound to `value` holds: a
    /// container `value` already is (an `is rw` return, a variable's cell) is
    /// shared as is; any other value has no container of its own, so it goes in
    /// a read-only cell and a later assignment to the element dies with "Cannot
    /// assign to an immutable value" (`ContainerCell::new_readonly`).
    // Cost: O(1).
    pub fn bound_element(value: Value) -> Self {
        // The cell that carries a term's value to a closure is no container
        // of the program (`my \t = 4; { f(k => t) }`).
        let value = if value.is_term_value_cell() {
            value.deref_container()
        } else {
            value
        };
        // A `Proxy` is a container of its own: a store runs its STORE.
        if matches!(
            value.view(),
            ValueView::ContainerRef(_) | ValueView::Proxy { .. }
        ) {
            return value;
        }
        // An element that does not exist yet is a place to store to.
        if value.is_hash_entry_ref_value() {
            return Value::container_ref(Gc::new(crate::value::ContainerCell::new(value)));
        }
        // A plain (not itemized) holder: the element has no Scalar, so an
        // aggregate reads and iterates as itself (`%h<a> := [1, 2]` is
        // `[1, 2]`, not `$[1, 2]`, #18566).
        Value::container_ref(Gc::new(crate::value::ContainerCell::new_readonly(
            value.descalarize().clone(),
        )))
    }

    /// Whether this is the cell that carries the value a sigilless term is
    /// bound to into the closures that read the term.
    // Cost: O(1).
    pub fn is_term_value_cell(&self) -> bool {
        self.is_container_ref()
            && matches!(self.view(), ValueView::ContainerRef(cell)
                if cell.readonly_kind() == Some(crate::ast::ReadonlyKind::ImmutableValue))
    }

    /// Whether this element slot stands for a bare value: it holds the
    /// read-only cell [`Self::bound_element`] made.
    // Cost: O(1).
    pub fn is_immutable_element(&self) -> bool {
        self.is_container_ref()
            && matches!(self.view(), ValueView::ContainerRef(cell)
                if cell.readonly_kind() == Some(crate::ast::ReadonlyKind::Immutable))
    }

    /// Construct an itemized `ContainerRef` holder from an existing cell.
    #[inline]
    pub fn container_ref_itemized(cell: Gc<crate::value::ContainerCell>) -> Self {
        Value::ContainerRefItemized(cell)
    }

    /// Construct an explicit `.VAR` view of an existing container cell.
    #[inline]
    pub fn container_view(cell: Gc<crate::value::ContainerCell>) -> Self {
        Value::ContainerView(cell)
    }

    /// Construct a `Promise` value from its shared payload.
    #[inline]
    pub fn promise(p: SharedPromise) -> Self {
        Value::Promise(p)
    }

    /// Construct a `Channel` value from its shared payload.
    #[inline]
    pub fn channel(c: SharedChannel) -> Self {
        Value::Channel(c)
    }

    /// Construct a `Version` value from its parts.
    #[inline]
    pub fn version(parts: Vec<VersionPart>, plus: bool, minus: bool) -> Self {
        Value::from_repr(ValueRepr::Version {
            parts,
            plus,
            minus,
            text: None,
        })
    }

    /// Construct a `Version` value from its parts, keeping the source spelling
    /// used for stringification (see `ValueRepr::Version::text`).
    #[inline]
    pub fn version_with_text(
        parts: Vec<VersionPart>,
        plus: bool,
        minus: bool,
        text: Option<Box<str>>,
    ) -> Self {
        Value::from_repr(ValueRepr::Version {
            parts,
            plus,
            minus,
            text,
        })
    }

    /// Construct a `RegexWithAdverbs` from its adverb payload (boxing it).
    #[inline]
    pub fn regex_with_adverbs(adverbs: RegexAdverbs) -> Self {
        Value::RegexWithAdverbs(Box::new(adverbs))
    }

    /// Construct an inclusive integer `Range`.
    #[inline]
    pub fn range(start: i64, end: i64) -> Self {
        Value::Range(start, end)
    }

    /// Construct an end-exclusive integer range (`a ..^ b`).
    #[inline]
    pub fn range_excl(start: i64, end: i64) -> Self {
        Value::RangeExcl(start, end)
    }

    /// Construct a start-exclusive integer range (`a ^.. b`).
    #[inline]
    pub fn range_excl_start(start: i64, end: i64) -> Self {
        Value::RangeExclStart(start, end)
    }

    /// Construct a both-exclusive integer range (`a ^..^ b`).
    #[inline]
    pub fn range_excl_both(start: i64, end: i64) -> Self {
        Value::RangeExclBoth(start, end)
    }

    /// Construct a `Rat` from an already-normalized numerator/denominator
    /// (use `make_rat` for the normalizing constructor).
    #[inline]
    pub fn rat_raw(num: i64, den: i64) -> Self {
        Value::Rat(num, den)
    }

    /// Construct a `FatRat` from an already-normalized numerator/denominator.
    #[inline]
    pub fn fat_rat_raw(num: i64, den: i64) -> Self {
        Value::FatRat(num, den)
    }

    /// Construct a `Complex` from real/imaginary parts.
    #[inline]
    pub fn complex(re: f64, im: f64) -> Self {
        Value::Complex(re, im)
    }

    /// Construct a `Seq` from an existing `SeqBody` (preserves reification /
    /// consumption identity — every `Value` built from the same `Arc<SeqBody>`
    /// observes the same `.cache`/consume state).
    #[inline]
    pub fn seq_body(body: Arc<SeqBody>) -> Self {
        Value::Seq(body)
    }

    /// `.cache`'s (docs/adr/0038 phase 3) return value for a `Seq` whose
    /// source is not yet reified: a `List`-typed handle sharing `body`'s
    /// reification/consumption core, WITHOUT pulling or cloning any
    /// elements — the raku contract measured is that `.cache.^name` answers
    /// `List` even on an infinite, still-untouched source. The original
    /// `Seq` value keeps reporting `Seq` (see [`SeqBody::as_list_view`]).
    #[inline]
    pub fn seq_list_view(body: &Arc<SeqBody>) -> Self {
        Value::Seq(body.as_list_view())
    }

    /// Listify a repetition of `xx`. A gather, and a `.map` / `.grep` or a
    /// `Seq.new($iterator)` nothing has read yet, keep their producer and cache through the shared Seq body
    /// as each element is requested.
    // Cost: O(1) for such a Seq or a non-Seq, O(n) for a Seq with n stored elements.
    pub fn listify_repeat_operand(self) -> Self {
        if let ValueView::Seq(body) = self.view() {
            if body.is_gather_source()
                || body.is_map_grep_source()
                || body.unpulled_iterator().is_some()
            {
                body.mark_cache_requested();
                return Self::seq_list_view(&body);
            }
            return Self::array(body.to_vec());
        }
        self
    }

    /// What one repetition of `LHS xx N` holds: a Seq as a List, and any other
    /// value without the container `LHS` reads it from (Rakudo's `nqp::decont`).
    ///
    /// A `.map` / `.grep` nothing has read yet becomes a List that runs it when
    /// it is read, once for all repetitions and for whoever else holds the Seq.
    // Cost: as [`Self::listify_repeat_operand`].
    pub fn into_repetition(self) -> Self {
        if self.is_seq_value() {
            return self.deitemize_element().listify_repeat_operand();
        }
        if let ValueView::LazyList(list) = self.view()
            && !list.in_list_context()
            && list.keep_elements().is_ok()
            && let Some(kept) = list.cache_lazy_view()
        {
            return kept;
        }
        self.deitemize_element()
    }

    /// `Some(list)` when `value` is a `SeqView::List`/`ItemList` handle (what
    /// [`Value::seq_list_view`] produced) — i.e. a value that Raku calls a
    /// `List` even though mutsu still represents it with a `Seq` body.
    ///
    /// Sites that ask a *structural* question about a value's Raku type —
    /// `eqv` (type-strict) and `.raku` (renders the type) — must see the
    /// `List`, not the `Seq`. Both call this to normalise first, so neither
    /// grows its own copy of the view rule (ADR-0038 S2's "one oracle" applied
    /// to representation as well as to the type name).
    ///
    /// Reads the body's live generation, so it answers the *current*
    /// reification state: a still-deferred body normalises to an empty list,
    /// exactly as a direct element read of the `Seq` handle would.
    pub fn seq_list_view_as_list(value: &Self) -> Option<Self> {
        match value.view() {
            ValueView::Seq(body) => match body.view() {
                crate::value::SeqView::List => Some(Value::array(body.to_vec())),
                crate::value::SeqView::ItemList => Some(Value::array(body.to_vec()).item()),
                crate::value::SeqView::Seq | crate::value::SeqView::ItemSeq => None,
            },
            _ => None,
        }
    }

    /// Construct a `HyperSeq` from an existing `SeqBody`.
    #[inline]
    pub fn hyper_seq_body(body: Arc<SeqBody>) -> Self {
        Value::HyperSeq(body)
    }

    /// Construct a `RaceSeq` from an existing `SeqBody`.
    #[inline]
    pub fn race_seq_body(body: Arc<SeqBody>) -> Self {
        Value::RaceSeq(body)
    }

    /// Construct a `Slip` from an existing shared element vector.
    #[inline]
    pub fn slip_arc(items: Arc<Vec<Value>>) -> Self {
        Value::Slip(items, false)
    }

    /// Construct a `Hash` from an existing backing store (non-itemized).
    #[inline]
    pub fn hash_with_data(h: Gc<HashData>) -> Self {
        Value::from_repr(ValueRepr::Hash(h, false))
    }

    /// Construct a `Hash` from an existing backing store, carrying the given
    /// per-holder itemization flag (mirrors `hash_with_data` + `.item`).
    #[inline]
    pub fn hash_with_data_itemized(h: Gc<HashData>, itemized: bool) -> Self {
        Value::from_repr(ValueRepr::Hash(h, itemized))
    }

    /// Construct a `Set` from an existing backing store and mutability flag.
    #[inline]
    pub fn set_parts(s: Gc<SetData>, is_mut: bool) -> Self {
        Value::Set(s, is_mut)
    }

    /// Construct a `Bag` from an existing backing store and mutability flag.
    #[inline]
    pub fn bag_parts(b: Gc<BagData>, is_mut: bool) -> Self {
        Value::Bag(b, is_mut)
    }

    /// Construct a `Mix` from an existing backing store and mutability flag.
    #[inline]
    pub fn mix_parts(m: Gc<MixData>, is_mut: bool) -> Self {
        Value::Mix(m, is_mut)
    }

    /// Re-flag a `Set`/`Bag`/`Mix` as mutable (`SetHash`, ...) or immutable.
    /// An unchanged flag keeps the same node (container identity: a
    /// `SetHash.SetHash` is the same object). A flip hands back a node no
    /// other holder shares — the mutable kinds mutate in place
    /// (`method_table::mutating::quanthash`), so a `SetHash` sharing its node with
    /// a `Set` would change that `Set` too. A node only this value holds (a
    /// freshly coerced result) is reused rather than copied. The flipped node
    /// drops the type name it was declared with: a `MixHash.new("a").Mix` is
    /// a `Mix`. Any other value is returned unchanged.
    // Cost: O(1) when the flag is unchanged or the node is unshared; O(n),
    // n = keys, for the copy of a shared node.
    pub fn quanthash_with_mutability(self, mutable: bool) -> Self {
        fn owned<T: crate::gc::Trace + Clone + 'static>(gc: Gc<T>) -> Gc<T> {
            // The source value was consumed: 1 means nobody else holds it.
            if Gc::strong_count(&gc) == 1 {
                gc
            } else {
                Gc::new((*gc).clone())
            }
        }
        // `Set[Int].new(1).SetHash` is a plain `SetHash`.
        macro_rules! untyped {
            ($gc:ident) => {{
                let mut gc = owned($gc);
                if gc.declared_type.is_some() {
                    let data = crate::gc::ContainerMakeMut::container_make_mut(&mut gc);
                    data.value_type = None;
                    data.key_type = None;
                    data.declared_type = None;
                }
                gc
            }};
        }
        match self.into_repr() {
            ValueRepr::Set(gc, m) if m != mutable => Value::set_parts(untyped!(gc), mutable),
            ValueRepr::Bag(gc, m) if m != mutable => Value::bag_parts(untyped!(gc), mutable),
            ValueRepr::Mix(gc, m) if m != mutable => Value::mix_parts(untyped!(gc), mutable),
            repr => Value::from_repr(repr),
        }
    }

    /// Construct an `Instance` from its parts (an existing identity: reuses
    /// `id`; use `make_instance`/`new_with_class` to mint a fresh object).
    #[inline]
    pub fn instance_parts(
        class_name: Symbol,
        attributes: crate::gc::Gc<InstanceAttrs>,
        id: u64,
    ) -> Self {
        Value::from_repr(ValueRepr::Instance {
            class_name,
            attributes,
            id,
        })
    }

    /// Construct a `LazyList` value from its shared payload.
    #[inline]
    pub fn lazy_list(l: crate::gc::Gc<LazyList>) -> Self {
        Value::LazyList(l)
    }

    /// Construct a DEFERRED `HashEntryRef` vivification token (`eager: false`
    /// — connects on read only through the cell a bound-var write installs).
    #[inline]
    pub fn hash_entry_ref(
        root: crate::value::EntryRoot,
        path: Vec<crate::value::EntryStep>,
    ) -> Self {
        Value::from_repr(ValueRepr::HashEntryRef {
            root,
            path,
            eager: false,
        })
    }

    /// Construct an EAGER `HashEntryRef` that reads the current node value on
    /// each access (used for live `for %h -> $p` iteration pairs, whose
    /// `.value` must reflect an in-loop `%h{$p.key} = X`).
    #[inline]
    pub fn hash_entry_ref_eager(
        root: crate::value::EntryRoot,
        path: Vec<crate::value::EntryStep>,
    ) -> Self {
        Value::from_repr(ValueRepr::HashEntryRef {
            root,
            path,
            eager: true,
        })
    }

    /// Construct a `Seq` over a not-yet-read file handle (`IO::Handle.lines`
    /// / `.words`) — the `SeqSource::IoLines` sibling of `Value::seq_deferred`.
    #[inline]
    pub fn lazy_io_lines(handle: Value, kv: bool, words: bool) -> Self {
        Value::seq_deferred(SeqSource::IoLines { handle, kv, words })
    }

    /// Construct a `LazyThunk` from an existing shared thunk payload
    /// (a raw pass-through mirroring `seq_arc`).
    #[inline]
    pub fn lazy_thunk(data: Arc<LazyThunkData>) -> Self {
        Value::LazyThunk(data)
    }

    /// Construct a `Mixin` from its parts, preserving the inner value's
    /// `Arc` identity (unlike `Value::mixin`, which re-wraps).
    #[inline]
    pub fn mixin_parts(
        inner: Arc<Value>,
        overrides: crate::gc::Gc<crate::value::MixinOverrides>,
    ) -> Self {
        Value::Mixin(inner, overrides)
    }

    /// Construct an `Enum` value from its parts.
    #[inline]
    pub fn enum_parts(enum_type: Symbol, key: Symbol, value: EnumValue, index: usize) -> Self {
        Value::from_repr(ValueRepr::Enum {
            enum_type,
            key,
            value,
            index,
        })
    }

    /// Construct a `Proxy` from its parts.
    #[inline]
    pub fn proxy_parts(
        fetcher: Value,
        storer: Value,
        subclass: Option<(Symbol, ProxySubclassAttrs)>,
        decontainerized: bool,
    ) -> Self {
        Value::from_repr(ValueRepr::Proxy {
            fetcher: Box::new(fetcher),
            storer: Box::new(storer),
            subclass,
            decontainerized,
            var_object: false,
        })
    }

    /// Construct a `ParametricRole` type object.
    #[inline]
    pub fn parametric_role(base_name: Symbol, type_args: Vec<Value>) -> Self {
        Value::from_repr(ValueRepr::ParametricRole {
            base_name,
            type_args,
        })
    }

    // ---- single-variant probes (no coercion) ----
    //
    // These test for exactly one representation variant. They are NOT the
    // Raku-semantic coercions (`.Int`, `.Num`, truthiness, stringification) —
    // those live elsewhere and go through method dispatch.

    /// The payload if this is exactly an `Int`. No coercion.
    #[inline]
    pub fn as_int(&self) -> Option<i64> {
        self.0.as_int()
    }

    /// The `(numerator, denominator)` if this is exactly a machine-sized
    /// `Rat` (a `FatRat` or `BigRat` is not). No coercion.
    #[inline]
    pub fn as_rat_parts(&self) -> Option<(i64, i64)> {
        self.0.as_rat_parts()
    }

    /// The payload if this is exactly a `Num`. No coercion.
    #[inline]
    pub fn as_num(&self) -> Option<f64> {
        self.0.as_num()
    }

    /// The payload if this is exactly a `Bool`. No coercion.
    #[inline]
    pub fn as_bool(&self) -> Option<bool> {
        self.0.as_bool()
    }

    /// The `Str` payload itself, unread: a tag probe for identity checks
    /// (`Arc::as_ptr` of a held body against it). No coercion.
    #[inline]
    pub fn as_str_body(&self) -> Option<&crate::value::StrBody> {
        self.0.as_str_body()
    }

    /// The string slice if this is exactly a `Str`. No coercion.
    #[inline]
    pub fn as_str(&self) -> Option<&str> {
        self.0.as_str()
    }

    /// The `Uni` payload if this is exactly a `Uni` (not a container
    /// holding one). No coercion.
    // Cost: O(1).
    #[inline]
    pub fn as_uni(&self) -> Option<&UniData> {
        self.0.as_uni()
    }

    /// The `Uni` payload handed to `f` for an in-place edit, visible to every
    /// holder of the value (they share its `Gc` node). `None` unless this is
    /// exactly a `Uni`. `f` must not re-enter the interpreter.
    // Cost: O(1) plus f.
    #[inline]
    pub fn with_uni_inplace<R>(&self, f: impl FnOnce(&mut UniData) -> R) -> Option<R> {
        self.0.with_uni_inplace(f)
    }

    /// Whether this is `Nil`.
    #[inline]
    pub fn is_nil(&self) -> bool {
        self.0.is_nil()
    }

    /// Whether this is `Nil` or `Nil` with a role mixed in (`Nil but R`).
    // Cost: O(1).
    pub fn is_nil_object(&self) -> bool {
        self.is_nil() || matches!(self.view(), ValueView::Mixin(inner, _) if inner.is_nil())
    }

    /// Whether this is a Junction (any flavour). A pure tag probe — unlike a
    /// `view()` match it cannot materialize a lazy Match, so dispatch-path
    /// junction scans must use this as their gate.
    #[inline]
    pub fn is_junction_value(&self) -> bool {
        self.0.is_junction()
    }

    /// Whether this is a `Sub`. A pure tag probe (see [`Self::is_junction_value`]).
    #[inline]
    pub fn is_sub_value(&self) -> bool {
        self.0.is_sub()
    }

    /// Whether this is an `Instance` (a `Mixin` is not). A pure tag probe,
    /// for a dispatch front that must refuse every other receiver cheaply.
    // Cost: O(1).
    #[inline]
    pub fn is_instance_value(&self) -> bool {
        self.0.is_instance()
    }

    /// Whether this is a `Proxy`. A pure tag probe (see [`Self::is_junction_value`]).
    #[inline]
    pub fn is_proxy_value(&self) -> bool {
        self.0.is_proxy()
    }

    /// Whether this is a `Proxy`, or a container holding one.
    // Cost: O(1).
    #[inline]
    pub fn holds_proxy(&self) -> bool {
        self.is_proxy_value()
            || (self.is_container_ref() && self.deref_container().is_proxy_value())
    }

    /// Whether this is a `Proxy` subclass instance read as a container (not
    /// its `.VAR` object, not decontainerized): a method call on it FETCHes.
    // Cost: O(1).
    #[inline]
    pub fn is_live_proxy_subclass(&self) -> bool {
        self.is_proxy_value()
            && matches!(
                self.view(),
                ValueView::Proxy {
                    subclass: Some(_),
                    decontainerized: false,
                    var_object: false,
                    ..
                }
            )
    }

    /// Whether this is a `Proxy` that `.VAR` produced: the container object
    /// itself, which a store lands as a value instead of FETCHing it.
    // Cost: O(1).
    #[inline]
    pub fn is_proxy_var_object(&self) -> bool {
        matches!(
            self.view(),
            ValueView::Proxy {
                var_object: true,
                ..
            }
        )
    }
    /// This `Proxy` as the object it is ([`Self::is_proxy_object`]); any other
    /// value unchanged.
    // Cost: O(1).
    pub fn proxy_object(&self) -> Self {
        match self.clone().into_proxy_parts() {
            Some((fetcher, storer, subclass, _)) => {
                Value::proxy_parts(fetcher, storer, subclass, true)
            }
            None => self.clone(),
        }
    }

    /// Whether this is a `Proxy` taken as the object it is: what `.VAR` answers,
    /// and what FETCH and STORE get as their invocant. A parameter binds it
    /// without a FETCH.
    // Cost: O(1).
    #[inline]
    pub fn is_proxy_object(&self) -> bool {
        matches!(
            self.view(),
            ValueView::Proxy {
                decontainerized: true,
                ..
            } | ValueView::Proxy {
                var_object: true,
                ..
            }
        )
    }

    /// Whether this is a string-keyed `Pair` (`ValueView::Pair`). A pure tag
    /// probe (see [`Self::is_junction_value`]) — dispatch-path named-argument
    /// scans use it so they cannot materialize a lazy Match.
    #[inline]
    pub fn is_string_pair_value(&self) -> bool {
        self.0.is_string_pair()
    }

    /// The [`crate::value::DispatchShape`] of the built-in type this type
    /// object stands for (`Int` for `Package("Int")`), or `None` for any other
    /// value. See `NanBox::type_object_shape`.
    #[inline]
    pub fn type_object_shape(&self) -> Option<crate::value::DispatchShape> {
        self.0.type_object_shape()
    }

    /// Whether a built-in method row declared `ANY_ARGS` may be handed this
    /// value as a positional argument (see `NanBox::is_plain_argument`). A
    /// pure tag probe (see [`Self::is_junction_value`]).
    #[inline]
    pub fn is_plain_argument(&self) -> bool {
        self.0.is_plain_argument()
    }

    /// Whether this is a lazily materialized `Match` (`ValueRepr::Match`). A
    /// pure tag probe: type-check fast paths use it to answer the ubiquitous
    /// constraints (`Match`/`Any`/`Mu`) without materializing.
    #[inline]
    pub fn is_lazy_match_value(&self) -> bool {
        self.0.as_match_node().is_some()
    }

    /// Whether this is a lazy `Match` whose attribute map nothing has built
    /// yet.
    // Cost: O(1).
    pub fn is_unbuilt_match_value(&self) -> bool {
        self.0
            .as_match_node()
            .is_some_and(|node| node.forced().is_none())
    }

    /// Whether this is a `Pair` or `ValuePair`. A pure tag probe (see
    /// [`Self::is_junction_value`]).
    #[inline]
    pub fn is_any_pair_value(&self) -> bool {
        self.0.is_any_pair()
    }

    /// Whether this is an enum member. A pure tag probe (see
    /// [`Self::is_junction_value`]).
    // Cost: O(1).
    #[inline]
    pub fn is_enum_value(&self) -> bool {
        self.0.is_enum()
    }

    /// Whether this is a `HashEntryRef`. A pure tag probe (see
    /// [`Self::is_junction_value`]).
    #[inline]
    pub fn is_hash_entry_ref_value(&self) -> bool {
        self.0.is_hash_entry_ref()
    }

    /// Whether this is a `LazyThunk`. A pure tag probe (see
    /// [`Self::is_junction_value`]).
    #[inline]
    pub fn is_lazy_thunk_value(&self) -> bool {
        self.0.is_lazy_thunk()
    }

    /// Whether a plain `$x = ...` scalar store can take this value through its
    /// narrow path (`Interpreter::exec_set_local_scalar_fast`). A pure tag
    /// probe (see [`Self::is_junction_value`]).
    #[inline]
    pub fn is_plain_scalar_store_payload(&self) -> bool {
        self.0.is_plain_scalar_store_payload()
    }

    /// Whether this value certainly cannot be shared by a `$s = $src`
    /// array-share store (it is not, and cannot resolve to, an `Array`/`Hash`).
    /// A pure tag probe (see [`Self::is_junction_value`]).
    #[inline]
    pub fn is_never_array_share_source(&self) -> bool {
        self.0.is_never_array_share_source()
    }

    /// Whether a `$` scalar store keeps this value exactly as it is (no
    /// itemization, no identity re-store). A pure tag probe (see
    /// [`Self::is_junction_value`]).
    #[inline]
    pub fn is_inert_scalar_store_payload(&self) -> bool {
        self.0.is_inert_scalar_store_payload()
    }

    /// Whether this is a plain object that a `$` scalar store keeps exactly as
    /// it is (see `NanBox::is_inert_instance_store_payload`).
    // Cost: O(1).
    #[inline]
    pub fn is_inert_instance_store_payload(&self) -> bool {
        self.0.is_inert_instance_store_payload()
    }

    /// Whether `view()` would be `ValueView::Array` — a tag probe (ADR-22594).
    #[inline]
    pub fn is_array_view_value(&self) -> bool {
        self.0.is_array_view()
    }

    /// Whether `view()` would be `ValueView::Instance` (a plain instance or a
    /// lazy `Match`, left unforced) — a tag probe (ADR-22594).
    #[inline]
    pub fn is_instance_view_value(&self) -> bool {
        self.0.is_instance_view()
    }

    /// Whether `view()` would be `ValueView::Rat`, `FatRat` or `BigRat` — a
    /// tag probe (ADR-22594).
    #[inline]
    pub fn is_rational_value(&self) -> bool {
        self.0.is_rational_view()
    }

    /// Whether this is a `WeakSub` — a tag probe (ADR-22594).
    #[inline]
    pub fn is_weak_sub_value(&self) -> bool {
        self.0.is_weak_sub()
    }

    /// Whether this is a `Scalar` item — a tag probe (ADR-22594).
    #[inline]
    pub fn is_scalar_item_value(&self) -> bool {
        self.0.is_scalar_item()
    }

    /// Whether `view()` would be `ValueView::Hash` — a tag probe (ADR-22594).
    #[inline]
    pub fn is_hash_view_value(&self) -> bool {
        self.0.is_hash_view()
    }

    /// Whether this is an `Array`/`List` node or a plain, non-itemized `Hash`
    /// node (see `NanBox::is_array_or_hash_node`).
    // Cost: O(1).
    #[inline]
    pub fn is_array_or_hash_node(&self) -> bool {
        self.0.is_array_or_hash_node()
    }

    /// Whether a local slot holding this value can be overwritten outright by a
    /// plain scalar store, rather than written *through*. A pure tag probe (see
    /// [`Self::is_junction_value`]).
    #[inline]
    pub fn is_plain_scalar_store_slot(&self) -> bool {
        self.0.is_plain_scalar_store_slot()
    }

    /// Whether a local slot holding this value can go straight to the stack on
    /// the `GetLocal` fast path (#8332). A pure tag probe (see
    /// [`Self::is_junction_value`]).
    #[inline]
    pub fn is_plain_local_read(&self) -> bool {
        self.0.is_plain_local_read()
    }

    /// Whether this is a `Str`. A pure tag probe: unlike `as_str().is_some()`
    /// it never flattens a strand list (ADR-0120).
    #[inline]
    pub fn is_str_value(&self) -> bool {
        self.0.is_str()
    }

    /// Whether this is a `Package` type object. A pure tag probe (see
    /// [`Self::is_junction_value`]).
    #[inline]
    pub fn is_package_value(&self) -> bool {
        self.0.is_package()
    }

    /// Whether this is a `Mixin`. A pure tag probe (see
    /// [`Self::is_junction_value`]).
    #[inline]
    pub fn is_mixin_value(&self) -> bool {
        self.0.is_mixin()
    }

    /// Whether this is a scalar leaf (`Int`, `Num`, `Str`, `Bool`, `Nil`, a type
    /// object) that no container walk descends into. A pure tag probe.
    #[inline]
    pub fn is_scalar_leaf(&self) -> bool {
        self.0.is_scalar_leaf()
    }

    /// `flat`'s instance-scan class of this word from its tag alone; see
    /// `peek::flat_scan_class`.
    #[inline]
    pub fn flat_scan_class(&self) -> Option<bool> {
        self.0.flat_scan_class()
    }

    /// Whether this is a `Seq`. A pure tag probe (see [`Self::is_junction_value`]).
    #[inline]
    pub fn is_seq_value(&self) -> bool {
        self.0.is_seq()
    }

    /// Whether this is a `Seq`, a `HyperSeq` or a `RaceSeq`, whose elements
    /// may still have to be pulled. A pure tag probe.
    // Cost: O(1).
    #[inline]
    pub fn holds_seq_body(&self) -> bool {
        self.0.holds_seq_body()
    }

    /// The body of a `Seq`, a `HyperSeq` or a `RaceSeq`.
    // Cost: O(1).
    pub fn seq_body_of(&self) -> Option<Arc<SeqBody>> {
        if !self.holds_seq_body() {
            return None;
        }
        match self.view() {
            ValueView::Seq(body) | ValueView::HyperSeq(body) | ValueView::RaceSeq(body) => {
                Some(Arc::clone(&body))
            }
            _ => None,
        }
    }

    /// Whether this is a List over a deferred `.map`/`.grep`/`gather` that
    /// still has elements to pull (`$seq.list`): a direct read of its stored
    /// elements misses them. A lazy one never ends and is not reported.
    // Cost: O(1).
    pub fn is_unread_list(&self) -> bool {
        self.is_seq_value()
            && matches!(self.view(), ValueView::Seq(body)
                if matches!(
                    body.view(),
                    crate::value::SeqView::List | crate::value::SeqView::ItemList
                ) && body.needs_touch()
                    && !body.is_lazy())
    }

    /// Whether this is an unread List ([`Self::is_unread_list`]) or a list
    /// holding one at any depth.
    // Cost: O(1) for a non-list, else O(n), n = nested elements.
    pub fn holds_unread_list(&self) -> bool {
        self.holds_in_lists(&Self::is_unread_list)
    }

    /// Whether this is a `Seq` or a List with elements that nothing has read
    /// yet, or a list holding one at any depth. A lazy one is not reported.
    // Cost: O(1) for a non-list, else O(n), n = nested elements.
    pub fn awaits_reading(&self) -> bool {
        self.holds_in_lists(&|value| {
            value.is_seq_value()
                && matches!(value.view(), ValueView::Seq(body)
                    if body.needs_touch() && !body.is_lazy())
        })
    }

    /// Whether `found` holds of this value or of an element of it at any depth.
    // Cost: O(1) for a non-list, else O(n) calls, n = nested elements.
    fn holds_in_lists(&self, found: &dyn Fn(&Value) -> bool) -> bool {
        /// Lists nested deeper than this are remembered: a list may hold
        /// itself.
        const UNTRACKED_DEPTH: usize = 4;
        fn search(
            value: &Value,
            found: &dyn Fn(&Value) -> bool,
            depth: usize,
            seen: &mut std::collections::HashSet<*const Value>,
        ) -> bool {
            if value.is_container_ref() {
                return search(&value.deref_container(), found, depth, seen);
            }
            let value = value.descalarize();
            found(value)
                || value.as_list_items().is_some_and(|items| {
                    (depth < UNTRACKED_DEPTH || seen.insert(items.as_ptr()))
                        && items
                            .iter()
                            .any(|item| search(item, found, depth + 1, seen))
                })
        }
        search(self, found, 0, &mut std::collections::HashSet::new())
    }

    /// Whether this is a read-only cell: an element bound to a bare value
    /// ([`Self::bound_element`]), a read-only binding, or a cell bound to one.
    // Cost: O(d), d = cells bound to one another, 0 for any other value.
    pub fn is_readonly_cell(&self) -> bool {
        self.is_container_ref()
            && matches!(self.view(), ValueView::ContainerRef(cell)
                if cell.is_readonly() || cell.load().is_readonly_cell())
    }

    /// Whether this is the read-only `Scalar` a routine hands out for a plain
    /// parameter it returns (`OpCode::ReadonlyParamCell`).
    // Cost: O(1).
    pub fn is_parameter_scalar(&self) -> bool {
        self.is_container_ref()
            && matches!(self.view(), ValueView::ContainerRef(cell)
                if cell.readonly_kind() == Some(crate::ast::ReadonlyKind::Alias))
    }

    /// Whether this is a `$`-held (item-view) `Seq` handle (ADR-21448 D1).
    // Cost: O(1).
    pub fn is_item_seq(&self) -> bool {
        matches!(self.view(), ValueView::Seq(body) if body.view().is_item())
    }

    /// Whether this could be, or could be hiding, a list that
    /// `Interpreter::list_str_needs_interpreter` would have to scan. A pure tag
    /// probe (see [`Self::is_junction_value`]); a `false` here is a definitive
    /// "not a list", so the caller can skip that scan's `deref_container`
    /// clone entirely.
    #[inline]
    pub fn may_hide_a_stringifiable_list(&self) -> bool {
        self.0.may_hide_a_stringifiable_list()
    }

    /// Whether this is a `Pair` or a plain `Hash`. A pure tag probe (see
    /// [`Self::is_junction_value`]).
    #[inline]
    pub fn is_pair_or_hash_value(&self) -> bool {
        self.0.is_pair_or_hash()
    }

    /// Whether this is a `LazyList`. A pure tag probe (see
    /// [`Self::is_junction_value`]).
    #[inline]
    pub fn is_lazy_list_value(&self) -> bool {
        self.0.is_lazy_list()
    }

    /// The [`crate::value::DispatchShape`] of this value, or `None` when it is
    /// not one of the plain receivers the zero-argument native dispatch table
    /// covers. A pure tag probe (see [`Self::is_junction_value`]) — it must
    /// stay one, since it gates a path taken on every method call.
    ///
    /// An opaque instance shape (`DispatchShape::is_opaque`) is not one: the
    /// value answers every protocol but its own class's rows as an object
    /// with no shape does. Only the table's receiver decode sees it
    /// ([`Self::receiver_shape`]).
    #[inline]
    pub fn dispatch_shape(&self) -> Option<crate::value::DispatchShape> {
        self.0.dispatch_shape().filter(|shape| !shape.is_opaque())
    }

    /// [`Self::dispatch_shape`], and also an opaque instance shape: what the
    /// method table's receiver decode (`method_table::Receiver::of`) reads.
    #[inline]
    pub fn receiver_shape(&self) -> Option<crate::value::DispatchShape> {
        self.0.dispatch_shape()
    }

    /// [`crate::value::DispatchShape::Seq`] for a settled, plain `Seq`, else
    /// `None`. Asked only after the Seq consumption step has run for the call
    /// (`Receiver::of_settled`): the step decides what the call does to the body.
    #[inline]
    pub fn settled_seq_shape(&self) -> Option<crate::value::DispatchShape> {
        self.0.settled_seq_shape()
    }

    /// Whether this is the `Any` type object (`Package("Any")`) — notably the
    /// value an uninitialized untyped scalar declaration seeds (PLAN 8.5
    /// step 3), which container-identity heuristics must treat like the old
    /// Nil seed (two distinct uninitialized scalars are not `=:=`).
    #[inline]
    pub fn is_any_type_object(&self) -> bool {
        matches!(self.view(), ValueView::Package(sym) if sym == crate::sym!("Any"))
    }

    /// Whether a positional subscript sees this value as a *one-element list
    /// holding itself* — raku's `Any.AT-POS`/`Any.EXISTS-POS` behaviour, which
    /// every non-Positional, non-Associative value inherits (`5[0]` is `5`,
    /// and index 0 is the only one that exists).
    ///
    /// True only for the plain scalar leaves. Everything that is Positional
    /// (Array, Buf, Range, Seq/Slip, LazyList), Associative (Hash, Set/Bag/Mix)
    /// or carries its own subscript protocol (Instance, a Mixin that is no
    /// plain allomorph) is excluded — it has real elements and its own answer. Type objects and `Nil` are
    /// excluded too: they are undefined, so raku's one-element list is empty
    /// for them and nothing exists.
    pub fn is_one_element_scalar(&self) -> bool {
        matches!(
            self.view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Num(_)
                | ValueView::Str(_)
                | ValueView::Bool(_)
                | ValueView::Rat(..)
                | ValueView::FatRat(..)
                | ValueView::BigRat(..)
                | ValueView::Complex(..)
                | ValueView::Pair(..)
                | ValueView::ValuePair(..)
                | ValueView::Enum { .. }
                | ValueView::Regex(_)
                | ValueView::RegexWithAdverbs(_)
                | ValueView::Sub(_)
                | ValueView::Routine { .. }
                | ValueView::Version { .. }
        ) || crate::value::types::is_plain_allomorph(self)
    }

    /// Whether a *positional* subscript sees this value as a one-element list
    /// holding itself. This is [`Self::is_one_element_scalar`] widened to the
    /// Associative containers: `Hash`/`Set`/`Bag`/`Mix` do `Associative` but
    /// not `Positional`, so `{a => 1}[0]` is the hash itself and `[1]` does not
    /// exist — while `{a => 1}{0}` stays an ordinary key lookup.
    ///
    /// Only callers that know the subscript was written with `[...]` may use
    /// this; where the bracket is unknown, use `is_one_element_scalar`, which
    /// leaves an Associative target to its own key protocol.
    pub fn is_one_element_under_positional_subscript(&self) -> bool {
        self.is_one_element_scalar() || self.0.is_associative_view()
    }

    // ---- consuming extractors (move the payload out) ----

    /// The backing store and kind if this is exactly an `Array`, consuming
    /// `self` without touching the refcount (unpack + forget).
    #[inline]
    pub fn into_array(self) -> Option<(Gc<ArrayData>, ArrayKind)> {
        match self.into_repr() {
            ValueRepr::Array(items, kind) => Some((items, kind)),
            // A raw `VMArray` (ADR-12666) views as a `List`; a caller that
            // rebuilds from the parts gets the high-level `List` back, which
            // is what Rakudo's binder hands a native routine.
            ValueRepr::VmArray(items) | ValueRepr::VmIterBuf(items) => {
                Some((items, ArrayKind::List))
            }
            _ => None,
        }
    }

    /// The proxy parts (fetcher, storer, subclass, decontainerized) if this
    /// is exactly a `Proxy`, consuming `self` (unbox + move).
    #[inline]
    #[allow(clippy::type_complexity)]
    pub fn into_proxy_parts(
        self,
    ) -> Option<(Value, Value, Option<(Symbol, ProxySubclassAttrs)>, bool)> {
        match self.into_repr() {
            ValueRepr::Proxy {
                fetcher,
                storer,
                subclass,
                decontainerized,
                ..
            } => Some((*fetcher, *storer, subclass, decontainerized)),
            _ => None,
        }
    }

    // ---- in-place payload mutation ----
    //
    // Closure-based `with_*_mut` entry points replace
    // `match &mut v { Value::Array(gc, k) => ... }` sites — a shape that
    // survives any representation by unpack/run/repack. While `Value` is the
    // enum they compile to a plain match (zero cost). Multi-variant mutable
    // matches become `if let`-chains over these (probe order preserved).

    /// Run `f` on the array payload if this is exactly an `Array`.
    /// Returns `None` (without calling `f`) otherwise.
    #[inline]
    pub fn with_array_mut<R>(
        &mut self,
        f: impl FnOnce(&mut Gc<ArrayData>, &mut ArrayKind) -> R,
    ) -> Option<R> {
        if !self.0.is_array_view() {
            return None;
        }
        Some(self.with_repr_mut(|r| match r {
            ValueRepr::Array(items, kind) => f(items, kind),
            // A raw `VMArray` (ADR-12666) views as a `List`; its tag is not an
            // `ArrayKind`, so a kind rewrite by `f` does not apply to it.
            ValueRepr::VmArray(items) | ValueRepr::VmIterBuf(items) => {
                f(items, &mut ArrayKind::List)
            }
            _ => unreachable!("with_array_mut probed an Array"),
        }))
    }

    /// Container-identity in-place mutation (§3): run `f` on the SHARED
    /// `ArrayData` backing this `Array` value, writing through the node so
    /// every by-value holder of the same container (an `@a` captured into a
    /// list, a `\(@a)`, an element holding the array) observes the write.
    /// `Gc::make_mut` (COW) is wrong for a mutation of a variable's own
    /// container — it detaches the container from its aliases the moment the
    /// backing is shared; Raku `=` copy semantics are enforced at copy time
    /// instead (`detach_shared_container`). Returns `None` for non-`Array`.
    #[inline]
    pub fn with_array_inplace<R>(
        &self,
        f: impl FnOnce(&mut ArrayData, ArrayKind) -> R,
    ) -> Option<R> {
        match self.view() {
            ValueView::Array(gc, kind) => {
                // SAFETY: audited aliased in-place container write (see
                // value::aliased_mut) — callers ensure no other borrow into
                // this node is live across `f` and no cross-thread access.
                let data = unsafe { crate::value::gc_contents_mut(&gc) };
                Some(f(data, kind))
            }
            _ => None,
        }
    }

    /// Read the elements still to come of a lazy `Array`, with no other thread
    /// replacing them meanwhile. `None` for any other value and once the tail
    /// is exhausted. `f` must be a leaf: no user code.
    // Cost: O(1) plus `f`.
    #[inline]
    pub fn read_lazy_tail<R>(
        &self,
        f: impl FnOnce(&ArrayData, &crate::value::LazyTail) -> R,
    ) -> Option<R> {
        let ValueView::Array(data, _) = self.view() else {
            return None;
        };
        data.lazy_tail.as_ref()?;
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, self);
        let tail = data.lazy_tail.as_deref().filter(|tail| !tail.done)?;
        Some(f(&data, tail))
    }

    /// The object identity of a Pair / ValuePair, for the `.WHICH` of a Pair
    /// that holds a container. `None` for any other value.
    // Cost: O(1).
    #[inline]
    pub fn pair_which_id(&self) -> Option<u64> {
        self.0.pair_which_id()
    }

    /// `Pair.freeze`: replace the pair's value, in the Pair object every
    /// holder shares, by a read-only container of its decontainerized value,
    /// and answer that value. An alias to an outer variable is severed (a
    /// later write to the variable no longer shows through), a typed
    /// container keeps its constraint, and the Pair keeps its identity, as
    /// rakudo's `freeze` binds `$!value` of the same object. A non-Pair is
    /// answered unchanged.
    // Cost: O(1).
    pub fn freeze_pair(&self) -> Value {
        let current = match self.view() {
            ValueView::Pair(_, v) | ValueView::ValuePair(_, v) => v.clone(),
            _ => return self.clone(),
        };
        let deref = current.deref_container();
        let constraint = match current.view() {
            ValueView::ContainerRef(old) => crate::value::lookup_container_constraint(&old),
            _ => None,
        };
        let frozen = crate::value::make_frozen_container(deref.clone(), constraint.as_deref());
        self.with_pair_inplace(|data| data.value = frozen);
        deref
    }

    /// Run `f` on the shared Pair payload in place.
    #[inline]
    pub fn with_pair_inplace<R>(&self, f: impl FnOnce(&mut PairData) -> R) -> Option<R> {
        self.0.with_pair_inplace(f)
    }

    /// Raku `=` copy semantics: if this Array/Hash's backing `Gc` is SHARED
    /// with another holder, return a fresh-`Gc` shallow copy (elements/values
    /// stay shared references — only the outer container is duplicated); a
    /// singly-owned container or non-container value passes through
    /// unchanged. This is the copy-time counterpart of the in-place mutation
    /// paths (container identity §3): mutations write through the shared
    /// node, so every place with copy semantics (`my @b = @a`, `is copy`
    /// params) must detach at copy time.
    // Cost: O(e), e = elements or entries of a shared Array/Hash (shallow copy);
    // O(1) when the node is singly owned or the value is not a container.
    pub fn detach_shared_container(self) -> Value {
        let fresh = match self.view() {
            ValueView::Array(gc, kind) if gc.strong_count() > 1 => Some(Value::array_with_kind(
                crate::gc::Gc::new((**gc).clone()),
                kind,
            )),
            ValueView::Hash(gc) if gc.strong_count() > 1 => Some(Value::hash_with_data_itemized(
                crate::gc::Gc::new((**gc).clone()),
                self.0.is_hash_itemized(),
            )),
            _ => None,
        };
        fresh.unwrap_or(self)
    }

    /// [`Value::detach_shared_container`] for a list assignment's copy (`my @b
    /// = @a`, an `@a is copy` parameter): when the array is another holder's
    /// container, the copy also settles its holes and drops the source's
    /// `is default(...)` ([`ArrayData::settle_for_list_assignment`], #10360).
    /// An unshared array is a value built for this very target and is kept as
    /// is. An element another holder reaches through its cell (`my $r :=
    /// %h<a>`) is copied by value ([`Value::own_element_containers`]).
    // Cost: O(1) for an unshared container; O(e), e = elements, for a copy.
    pub fn copy_for_list_assignment(self) -> Value {
        // A shaped array keeps its holes: it is the fixed-size container a
        // declaration (`my @a[3]`) made, never an element-by-element copy.
        let shared = matches!(
            self.view(),
            ValueView::Array(gc, kind) if gc.strong_count() > 1 && !kind.is_shaped()
        );
        let mut detached = self.detach_shared_container();
        if shared {
            detached.with_array_mut(|items, kind| {
                if items.initialized.is_some() || items.default.is_some() {
                    Gc::make_mut(items).settle_for_list_assignment(*kind);
                }
            });
        }
        detached.own_element_containers()
    }

    /// This Array or Hash with a container of its own for each element, as an
    /// assignment leaves its target: an element that is a cell shared with the
    /// source (a variable bound to it, or the read-only cell of a bare value)
    /// becomes the value the cell holds, and a hash that kept its values bare
    /// (a slurpy `*%h`) becomes an ordinary one. Any other value, a List, and
    /// a container with no such element pass through. `self` must be the
    /// target's own copy or a value nobody else holds.
    // Cost: O(e), e = elements (one tag test each when nothing changes).
    pub fn own_element_containers(mut self) -> Value {
        if let ValueView::Hash(data) = self.view() {
            if !data.bare_values && !data.map.values().any(Value::names_container) {
                return self;
            }
            self.with_hash_mut(|data| {
                let data = Gc::make_mut(data);
                for value in data.map.values_mut() {
                    *value = std::mem::replace(value, Value::NIL)
                        .into_copied_element()
                        .itemize_for_hash_element();
                }
                data.bare_values = false;
                data.storage_cells = false;
            });
            return self;
        }
        let holds_cells = matches!(
            self.view(),
            ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray)
                if !items.has_native_backing() && items.iter().any(Value::names_container)
        );
        if holds_cells {
            self.with_array_mut(|items, _| {
                for item in Gc::make_mut(items).live_mut() {
                    *item = std::mem::replace(item, Value::NIL).into_copied_element();
                }
            });
            return crate::value::array_coerce::itemize_real_array_elements(self);
        }
        self
    }

    /// The container an `@` variable's list assignment stores: like
    /// [`Value::copy_for_list_assignment`], but the result never keeps holes
    /// or an `is default(...)` it did not declare, also when the array is
    /// unshared. An unshared array reaching an assignment is a temporary
    /// (`my @c = @a.clone`, `my @p = $s.split(" ")`): it becomes the
    /// variable's container as is, with only its hole/default metadata
    /// settled in place (#10360).
    // Cost: O(1) for an unshared container without holes or a default; O(e),
    // e = elements, otherwise.
    pub fn into_list_assignment_container(self) -> Value {
        let mut detached = self.copy_for_list_assignment();
        detached.with_array_mut(|items, kind| {
            if !kind.is_shaped() && (items.initialized.is_some() || items.default.is_some()) {
                Gc::make_mut(items).settle_for_list_assignment(*kind);
            }
        });
        detached
    }

    /// Run `f` on the hash payload if this is exactly a `Hash`.
    /// Returns `None` (without calling `f`) otherwise.
    #[inline]
    pub fn with_hash_mut<R>(&mut self, f: impl FnOnce(&mut Gc<HashData>) -> R) -> Option<R> {
        if !self.0.is_hash_view() {
            return None;
        }
        Some(self.with_repr_mut(|r| match r {
            ValueRepr::Hash(h, _) | ValueRepr::VmHash(h) => f(h),
            _ => unreachable!("with_hash_mut probed a Hash"),
        }))
    }

    /// Run `f` on the set payload (store + mutability flag) if this is
    /// exactly a `Set`. Returns `None` (without calling `f`) otherwise.
    #[inline]
    pub fn with_set_mut<R>(
        &mut self,
        f: impl FnOnce(&mut Gc<SetData>, &mut bool) -> R,
    ) -> Option<R> {
        if !(self.0.is_set_kind(false) || self.0.is_set_kind(true)) {
            return None;
        }
        Some(self.with_repr_mut(|r| match r {
            ValueRepr::Set(s, is_mut) => f(s, is_mut),
            _ => unreachable!("with_set_mut probed a Set"),
        }))
    }

    /// Run `f` on the bag payload (store + mutability flag) if this is
    /// exactly a `Bag`. Returns `None` (without calling `f`) otherwise.
    #[inline]
    pub fn with_bag_mut<R>(
        &mut self,
        f: impl FnOnce(&mut Gc<BagData>, &mut bool) -> R,
    ) -> Option<R> {
        if !(self.0.is_bag_kind(false) || self.0.is_bag_kind(true)) {
            return None;
        }
        Some(self.with_repr_mut(|r| match r {
            ValueRepr::Bag(b, is_mut) => f(b, is_mut),
            _ => unreachable!("with_bag_mut probed a Bag"),
        }))
    }

    /// Run `f` on the mix payload (store + mutability flag) if this is
    /// exactly a `Mix`. Returns `None` (without calling `f`) otherwise.
    #[inline]
    pub fn with_mix_mut<R>(
        &mut self,
        f: impl FnOnce(&mut Gc<MixData>, &mut bool) -> R,
    ) -> Option<R> {
        if !(self.0.is_mix_kind(false) || self.0.is_mix_kind(true)) {
            return None;
        }
        Some(self.with_repr_mut(|r| match r {
            ValueRepr::Mix(m, is_mut) => f(m, is_mut),
            _ => unreachable!("with_mix_mut probed a Mix"),
        }))
    }

    /// Run `f` on the sub payload if this is exactly a `Sub`.
    /// Returns `None` (without calling `f`) otherwise.
    #[inline]
    pub fn with_sub_mut<R>(
        &mut self,
        f: impl FnOnce(&mut crate::gc::Gc<SubData>) -> R,
    ) -> Option<R> {
        if !self.0.is_sub() {
            return None;
        }
        Some(self.with_repr_mut(|r| match r {
            ValueRepr::Sub(data) => f(data),
            _ => unreachable!("with_sub_mut probed a Sub"),
        }))
    }

    /// Run `f` on the hash-entry-ref payload (root + path) if this is exactly a
    /// `HashEntryRef`. Returns `None` (without calling `f`) otherwise. Used e.g.
    /// to resync the COW hash pointer after a store.
    #[inline]
    pub fn with_hash_entry_ref_mut<R>(
        &mut self,
        f: impl FnOnce(&mut crate::value::EntryRoot, &mut Vec<crate::value::EntryStep>) -> R,
    ) -> Option<R> {
        if !self.0.is_hash_entry_ref() {
            return None;
        }
        Some(self.with_repr_mut(|r| match r {
            ValueRepr::HashEntryRef { root, path, .. } => f(root, path),
            _ => unreachable!("with_hash_entry_ref_mut probed a HashEntryRef"),
        }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn view_roundtrips_scalars() {
        assert!(matches!(Value::int(42).view(), ValueView::Int(42)));
        assert!(matches!(Value::num(1.5).view(), ValueView::Num(f) if f == 1.5));
        assert!(matches!(Value::TRUE.view(), ValueView::Bool(true)));
        assert!(matches!(Value::FALSE.view(), ValueView::Bool(false)));
        assert!(matches!(Value::NIL.view(), ValueView::Nil));
    }

    #[test]
    fn probes_are_exact_not_coercing() {
        assert_eq!(Value::int(7).as_int(), Some(7));
        assert_eq!(Value::num(7.0).as_int(), None);
        assert_eq!(Value::str("x".to_string()).as_str(), Some("x"));
        assert_eq!(Value::int(0).as_str(), None);
        assert!(Value::NIL.is_nil());
        assert!(!Value::int(0).is_nil());
    }

    #[test]
    fn view_borrows_pointer_payloads() {
        let v = Value::array(vec![Value::int(1), Value::int(2)]);
        match v.view() {
            ValueView::Array(items, kind) => {
                assert_eq!(items.items.len(), 2);
                assert_eq!(kind, ArrayKind::List);
            }
            other => panic!("expected array view, got {other:?}"),
        }
    }
}
