//! `NanBox` -> `ValueView` borrowed decode (the post-flip `Value::view()`
//! body), plus the word-level accessors behind the wall's `as_*` probes.
//!
//! Lifetimes: every `&'a` handed out here points into a payload allocation
//! whose one strong reference is owned by the word itself. The caller borrows
//! the `NanBox` for `'a`, so the payload cannot be released while the borrow
//! lives; smart-pointer payloads are reconstructed by value inside
//! [`RefGuard`]s (never dropped), pointee references are derived from the raw
//! payload address.

use super::peek_typed::{word_is_instance, word_is_kind};
use super::*;

// The kind sets of the scalar read/store tag predicates below, as masks
// (`word_kind_in_mask`): each lists exactly the kinds its predicate's doc
// names.
const IS_PLAIN_SCALAR_STORE_PAYLOAD_KINDS: u128 = kind_mask(&[
    Kind::VarRef,
    Kind::Proxy,
    Kind::Seq,
    Kind::Slip,
    Kind::SlipItemized,
    Kind::SlipShared,
    Kind::SlipSharedItemized,
    Kind::LazyList,
    Kind::ContainerRef,
    Kind::ContainerRefItemized,
    Kind::ContainerRefBoundItemized,
    Kind::ContainerRefBoundDecont,
    Kind::ContainerView,
    Kind::HashEntryRef,
    Kind::LazyThunk,
    Kind::Scalar,
    Kind::Nil,
]);

const IS_PLAIN_SCALAR_STORE_SLOT_KINDS: u128 = kind_mask(&[
    Kind::ContainerRef,
    Kind::ContainerRefItemized,
    Kind::ContainerRefBoundItemized,
    Kind::ContainerRefBoundDecont,
    Kind::ContainerView,
    Kind::Proxy,
    Kind::HashEntryRef,
]);

const IS_PLAIN_LOCAL_READ_KINDS: u128 = kind_mask(&[
    Kind::ContainerRef,
    Kind::ContainerRefItemized,
    Kind::ContainerRefBoundItemized,
    Kind::ContainerRefBoundDecont,
    Kind::ContainerView,
    Kind::Proxy,
    Kind::HashEntryRef,
    Kind::LazyThunk,
    Kind::Nil,
]);

const IS_INERT_SCALAR_STORE_PAYLOAD_KINDS: u128 = kind_mask(&[
    Kind::Str,
    Kind::BigInt,
    Kind::IntBoxed,
    Kind::Rat,
    Kind::FatRat,
    Kind::BigRat,
    Kind::Complex,
    Kind::Bool,
    Kind::Package,
    Kind::Pair,
    Kind::ValuePair,
]);

// Kind sets that view as one `ValueView` variant (ADR-22594 D1): a predicate
// that only asks "is this a Range/Array/..." answers from the word through
// these instead of building the view. Each lists exactly the kinds whose
// `view_kind` arm returns that variant.
const RANGE_VIEW_KINDS: u128 = kind_mask(&[
    Kind::Range,
    Kind::RangeExcl,
    Kind::RangeExclStart,
    Kind::RangeExclBoth,
    Kind::GenericRange,
]);

const ARRAY_VIEW_KINDS: u128 = kind_mask(&[
    Kind::ArrayList,
    Kind::ArrayArray,
    Kind::ArrayItemList,
    Kind::ArrayItemArray,
    Kind::ArrayShaped,
    Kind::ArrayItemShaped,
    Kind::ArrayLazy,
    Kind::VmArray,
    Kind::VmIterBuf,
]);

const ASSOCIATIVE_VIEW_KINDS: u128 = kind_mask(&[
    Kind::HashPlain,
    Kind::HashItemized,
    Kind::VmHash,
    Kind::SetImm,
    Kind::SetMut,
    Kind::BagImm,
    Kind::BagMut,
    Kind::MixImm,
    Kind::MixMut,
]);

const INSTANCE_VIEW_KINDS: u128 = kind_mask(&[Kind::Instance, Kind::InstanceItemized, Kind::Match]);

const RATIONAL_VIEW_KINDS: u128 = kind_mask(&[Kind::Rat, Kind::FatRat, Kind::BigRat]);

const IS_NEVER_ARRAY_SHARE_SOURCE_KINDS: u128 = kind_mask(&[
    Kind::Str,
    Kind::BigInt,
    Kind::IntBoxed,
    Kind::Rat,
    Kind::FatRat,
    Kind::BigRat,
    Kind::Complex,
    Kind::Bool,
    Kind::Package,
    Kind::Pair,
    Kind::ValuePair,
    Kind::Range,
    Kind::RangeExcl,
    Kind::RangeExclStart,
    Kind::RangeExclBoth,
    Kind::Instance,
    Kind::InstanceItemized,
    Kind::Enum,
]);

/// Borrow the pointee of an `Arc`-kind word.
///
/// # Safety
/// `bits` must be a live word packed with an `Arc<T>` payload, borrowed for `'a`.
#[inline]
unsafe fn peek_arc<'a, T>(bits: u64) -> &'a T {
    unsafe { &*std::ptr::with_exposed_provenance::<T>(addr_of_payload(bits)) }
}

/// Clone the owned `Arc` held by a live word without consuming its reference.
///
/// # Safety
/// `bits` must be a live word packed with an `Arc<T>` payload.
#[inline]
unsafe fn clone_arc<T>(bits: u64) -> Arc<T> {
    let arc = ManuallyDrop::new(unsafe { take_arc::<T>(bits) });
    Arc::clone(&arc)
}

/// Borrow the pointee of a `Gc`-kind word.
///
/// # Safety
/// `bits` must be a live word packed with a `Gc<T>` payload, borrowed for `'a`.
#[inline]
pub(super) unsafe fn peek_gc<'a, T: Trace + 'static>(bits: u64) -> &'a T {
    let g = ManuallyDrop::new(unsafe { take_gc::<T>(bits) });
    // SAFETY: the pointee outlives 'a because the word owns a strong Gc
    // reference for at least that long; `g` is only a borrow-shaped handle.
    unsafe { std::mem::transmute::<&T, &'a T>(&g) }
}

/// # Safety
/// `bits` must be a live word packed with an `Arc<T>` payload, borrowed for `'a`.
#[inline]
unsafe fn arc_guard<'a, T>(bits: u64) -> ArcRef<'a, T> {
    RefGuard::from_reconstructed(unsafe { take_arc::<T>(bits) })
}

/// # Safety
/// `bits` must be a live word packed with a `Gc<T>` payload, borrowed for `'a`.
#[inline]
pub(super) unsafe fn gc_guard<'a, T: Trace + 'static>(bits: u64) -> GcRef<'a, T> {
    RefGuard::from_reconstructed(unsafe { take_gc::<T>(bits) })
}

impl NanBox {
    /// Decode into a borrowed [`ValueView`] — the post-flip `Value::view()`.
    #[inline]
    pub(in crate::value) fn view(&self) -> ValueView<'_> {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Int(v) => ValueView::Int(v),
            Classified::Num(f) => ValueView::Num(f),
            // SAFETY: the word is live for the duration of the &self borrow
            // and was packed with exactly this kind -> payload-type mapping.
            Classified::Kind(kind) => unsafe { view_kind(kind, bits) },
        }
    }

    /// Run `f` on the shared RakuAST node payload in place.
    ///
    /// RakuAST model nodes are otherwise immutable, but builder methods such as
    /// `StatementList.add-statement` deliberately mutate the node shared by all
    /// holders. Keep that exceptional aliased write behind the NanBox wall so
    /// the payload kind check and raw-address access live in one place.
    #[inline]
    pub(in crate::value) fn with_rakuast_inplace<R>(
        &self,
        f: impl FnOnce(&mut crate::rakuast::RakuAstNode) -> R,
    ) -> Option<R> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::RakuAst)) {
            return None;
        }
        // SAFETY: a RakuAST payload is an Arc<RakuAstNode>. Native model
        // mutators execute synchronously and do not re-enter the VM while this
        // borrow is live. The mutation must write through the shared node (COW
        // would make aliases observe different ASTs).
        let node = unsafe { &mut *std::ptr::with_exposed_provenance_mut(addr_of_payload(bits)) };
        Some(f(node))
    }

    /// Run `f` on the shared Pair payload in place.
    ///
    /// Pair attributes are directly mutable through `nqp::bindattr`; the
    /// mutation must therefore reach the Gc node shared by every copied Pair
    /// value instead of decoding and repacking one holder.
    #[inline]
    pub(in crate::value) fn with_pair_inplace<R>(
        &self,
        f: impl FnOnce(&mut PairData) -> R,
    ) -> Option<R> {
        let bits = self.0.get();
        if !matches!(
            classify(bits),
            Classified::Kind(Kind::Pair | Kind::ValuePair)
        ) {
            return None;
        }
        let gc = ManuallyDrop::new(unsafe { take_gc::<PairData>(bits) });
        // SAFETY: Pair mutation is synchronous and the caller must not hold a
        // borrow into the payload across the closure, just like other
        // audited aliased Gc writes in this module.
        let data = unsafe { crate::value::gc_contents_mut(&*gc) };
        Some(f(data))
    }

    /// The key and value of a word that views as `ValueView::Pair` (a Pair
    /// or ValuePair whose key is a string) — what that variant carries.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn as_string_pair(&self) -> Option<(&String, &Value)> {
        let bits = self.0.get();
        if !matches!(
            classify(bits),
            Classified::Kind(Kind::Pair | Kind::ValuePair)
        ) {
            return None;
        }
        // SAFETY: both Pair kinds carry a Gc<PairData>, live for the &self
        // borrow (the `view_kind` mapping).
        let p = unsafe { peek_gc::<PairData>(bits) };
        match &p.key {
            PairKey::String(key) => Some((key, &p.value)),
            PairKey::Shared(body) => Some((body.flat_string(), &p.value)),
            PairKey::Value(_) => None,
        }
    }

    /// The object identity of a Pair / ValuePair (minted on first use), or
    /// `None` for any other value.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn pair_which_id(&self) -> Option<u64> {
        let bits = self.0.get();
        if !matches!(
            classify(bits),
            Classified::Kind(Kind::Pair | Kind::ValuePair)
        ) {
            return None;
        }
        // SAFETY: both Pair kinds carry a Gc<PairData>; the word owns a strong
        // reference for the whole call, and `WhichId` is read atomically.
        let p = unsafe { peek_gc::<PairData>(bits) };
        Some(p.which_id.get())
    }

    /// True iff this is a big-integer-backed rational tagged as a FatRat.
    #[inline]
    pub(in crate::value) fn is_bigfatrat(&self) -> bool {
        let bits = self.0.get();
        if let Classified::Kind(Kind::BigRat) = classify(bits) {
            // SAFETY: BigRat words carry an Arc<BigRatBox>.
            unsafe { peek_arc::<BigRatBox>(bits) }.2
        } else {
            false
        }
    }

    /// The payload if this is an `Int` (inline or boxed). No coercion.
    #[inline]
    pub(in crate::value) fn as_int(&self) -> Option<i64> {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Int(v) => Some(v),
            // SAFETY: IntBoxed words carry an Arc<i64>.
            Classified::Kind(Kind::IntBoxed) => Some(*unsafe { peek_arc::<i64>(bits) }),
            _ => None,
        }
    }

    /// The `(numerator, denominator)` if this is a machine-sized `Rat`. No
    /// coercion.
    #[inline]
    pub(in crate::value) fn as_rat_parts(&self) -> Option<(i64, i64)> {
        let bits = self.0.get();
        match classify(bits) {
            // SAFETY: Rat words carry an Arc<I64Pair>.
            Classified::Kind(Kind::Rat) => {
                let p = unsafe { peek_arc::<I64Pair>(bits) };
                Some((p.0, p.1))
            }
            _ => None,
        }
    }

    /// The payload if this is a `Num`. No coercion.
    #[inline]
    pub(in crate::value) fn as_num(&self) -> Option<f64> {
        match classify(self.0.get()) {
            Classified::Num(f) => Some(f),
            _ => None,
        }
    }

    /// The payload if this is a `Bool`. No coercion.
    #[inline]
    pub(in crate::value) fn as_bool(&self) -> Option<bool> {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Kind(Kind::Bool) => Some(inline_payload(bits) != 0),
            _ => None,
        }
    }

    /// The `StrBody` payload if this is a `Str`, without reading it: a tag
    /// test and a pointer, for callers that compare string identity.
    #[inline]
    pub(in crate::value) fn as_str_body(&self) -> Option<&crate::value::StrBody> {
        let bits = self.0.get();
        match classify(bits) {
            // SAFETY: Str words carry an Arc<StrBody>, live for the &self
            // borrow (the same mapping `as_str` uses).
            Classified::Kind(Kind::Str) => Some(unsafe { peek_arc::<crate::value::StrBody>(bits) }),
            _ => None,
        }
    }

    /// The string slice if this is a `Str`. No coercion.
    #[inline]
    pub(in crate::value) fn as_str(&self) -> Option<&str> {
        let bits = self.0.get();
        match classify(bits) {
            // SAFETY: Str words carry an Arc<StrBody>.
            Classified::Kind(Kind::Str) => {
                Some(unsafe { peek_arc::<crate::value::StrBody>(bits) }.as_str())
            }
            _ => None,
        }
    }

    /// [`Self::as_uni`] for an in-place edit of the shared node.
    // Cost: O(1) plus f.
    #[inline]
    pub(in crate::value) fn with_uni_inplace<R>(
        &self,
        f: impl FnOnce(&mut UniData) -> R,
    ) -> Option<R> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::Uni)) {
            return None;
        }
        // SAFETY: Uni words carry a Gc<UniData>; the word owns a strong
        // reference for the whole call, and `ManuallyDrop` keeps this
        // borrow-shaped handle from releasing it.
        let gc = ManuallyDrop::new(unsafe { take_gc::<UniData>(bits) });
        // SAFETY: audited aliased in-place container write (see
        // value::aliased_mut and docs/gc-contents-mut-inventory.md): every
        // caller's `f` is a pure codepoint edit (push/shift/set/splice) that
        // never re-enters the interpreter, so no other borrow into the node
        // is live across it. A program racing two threads on one `Uni`
        // without synchronization may corrupt that `Uni`, as on rakudo.
        let data = unsafe { crate::value::gc_contents_mut(&*gc) };
        Some(f(data))
    }

    /// The codepoint store's holder if this is a `Uni`. A tag test and a
    /// payload peek, where `view()` decodes through the out-of-line
    /// `view_kind` match.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn as_uni(&self) -> Option<&UniData> {
        let bits = self.0.get();
        match classify(bits) {
            // SAFETY: Uni words carry a Gc<UniData>, live for the &self
            // borrow (the same mapping `view_kind` uses).
            Classified::Kind(Kind::Uni) => Some(unsafe { peek_gc::<UniData>(bits) }),
            _ => None,
        }
    }

    /// Whether this word is `Nil`.
    #[inline]
    pub(in crate::value) fn is_nil(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Nil))
    }

    /// The `SubData` pointee if this is a `Sub` (the `as_sub` probe).
    #[inline]
    pub(in crate::value) fn as_sub_data(&self) -> Option<&SubData> {
        let bits = self.0.get();
        match classify(bits) {
            // SAFETY: Sub words carry a Gc<SubData>.
            Classified::Kind(Kind::Sub) => Some(unsafe { peek_gc::<SubData>(bits) }),
            _ => None,
        }
    }

    /// Whether this word is an itemized `Hash` (the `hash_is_itemized` probe).
    #[inline]
    pub(in crate::value) fn is_hash_itemized(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::HashItemized))
    }

    /// Whether this word is an itemized `Instance` (the
    /// `instance_is_itemized` probe).
    #[inline]
    pub(in crate::value) fn is_instance_itemized(&self) -> bool {
        word_is_kind(self.0.get(), Kind::InstanceItemized)
    }

    /// Whether this word is a raw nqp `VMArray` (ADR-12666).
    #[inline]
    pub(in crate::value) fn is_vm_array(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::VmArray))
    }

    /// Whether this word is an `IterationBuffer` storage view (ADR-12666).
    #[inline]
    pub(in crate::value) fn is_iteration_buffer_view(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::VmIterBuf))
    }

    /// Whether this word is a `BOOTInt` / `BOOTNum` / `BOOTStr` box
    /// (ADR-11553 §3.1): an `Instance` of one of those three classes.
    #[inline]
    pub(in crate::value) fn is_boot_scalar_box(&self) -> bool {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Kind(Kind::Instance | Kind::InstanceItemized) => {
                // SAFETY: Instance words carry a `Gc<InstanceAttrs>`.
                let attrs = unsafe { peek_gc::<InstanceAttrs>(bits) };
                let class = attrs.class_name();
                class == crate::symbol::wk::boot_int()
                    || class == crate::symbol::wk::boot_num()
                    || class == crate::symbol::wk::boot_str()
            }
            _ => false,
        }
    }

    /// Whether the binder must hllize this word: a raw `VMArray`/`VMHash`, a
    /// `BOOTInt`/`BOOTNum`/`BOOTStr` box, or one of those three type objects
    /// -- `Value::needs_hllize_for_binding` with one classification, so the
    /// common immediate `Int`/`Num` answers after the page test (#20099).
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn needs_hllize_for_binding(&self) -> bool {
        let bits = self.0.get();
        let is_boot = |class: Symbol| {
            class == crate::symbol::wk::boot_int()
                || class == crate::symbol::wk::boot_num()
                || class == crate::symbol::wk::boot_str()
        };
        match classify(bits) {
            Classified::Kind(Kind::VmArray | Kind::VmHash) => true,
            Classified::Kind(Kind::Instance | Kind::InstanceItemized) => {
                // SAFETY: Instance words carry a `Gc<InstanceAttrs>`.
                let attrs = unsafe { peek_gc::<InstanceAttrs>(bits) };
                is_boot(attrs.class_name())
            }
            Classified::Kind(Kind::Package) => is_boot(Symbol::from_id(inline_payload(bits))),
            _ => false,
        }
    }

    /// Whether this word is a raw nqp `VMHash` (ADR-12666).
    #[inline]
    pub(in crate::value) fn is_vm_hash(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::VmHash))
    }

    /// Whether this word is an itemized `Slip` (the `slip_is_itemized` probe).
    #[inline]
    pub(in crate::value) fn is_slip_itemized(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(Kind::SlipItemized | Kind::SlipSharedItemized)
        )
    }

    /// Element slice if this is an Array/Seq/HyperSeq/RaceSeq/Slip,
    /// borrowed from the payload (the `as_list_items` accessor).
    #[inline]
    pub(in crate::value) fn as_list_slice(&self) -> Option<&[Value]> {
        let bits = self.0.get();
        let Classified::Kind(kind) = classify(bits) else {
            return None;
        };
        // SAFETY (both arms): kind-checked payload types per `payload_op`.
        match kind {
            Kind::ArrayList
            | Kind::ArrayArray
            | Kind::ArrayItemList
            | Kind::ArrayItemArray
            | Kind::ArrayShaped
            | Kind::ArrayItemShaped
            | Kind::ArrayLazy
            | Kind::VmArray
            | Kind::VmIterBuf => Some(unsafe { peek_gc::<ArrayData>(bits) }.live_slice_raw()),
            // A shared Slip's payload is a `Gc<SlipNode>` (ADR-17658).
            Kind::Slip | Kind::SlipItemized | Kind::SlipShared | Kind::SlipSharedItemized => unsafe {
                match kind {
                    Kind::Slip | Kind::SlipItemized => Some(&peek_arc::<Vec<Value>>(bits)[..]),
                    _ => Some(peek_gc::<crate::value::SlipNode>(bits).items()),
                }
            },
            Kind::Seq | Kind::HyperSeq | Kind::RaceSeq => {
                Some(&unsafe { peek_arc::<crate::value::SeqBody>(bits) }[..])
            }
            _ => None,
        }
    }

    /// Whether this word can hold no `Gc` edge at all: an inline `Int` or
    /// `Num`, or an `Arc` payload of plain data (`Str`, a boxed or big `Int`,
    /// the `Rat` family, `Complex`, `Version`). `gc_trace` yields
    /// nothing for these; asking first spares the cycle collector the
    /// node, shared-box and regex probes for every string in a large array.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn is_gc_leaf(&self) -> bool {
        match classify(self.0.get()) {
            Classified::Int(_) | Classified::Num(_) => true,
            Classified::Kind(kind) => matches!(
                kind,
                Kind::Str
                    | Kind::BigInt
                    | Kind::IntBoxed
                    | Kind::Rat
                    | Kind::FatRat
                    | Kind::BigRat
                    | Kind::Complex
                    | Kind::Version
            ),
        }
    }

    /// Whether this word's `Arc` payload — for the kinds whose payload is an
    /// `Arc`-shared wrapper that can hold `Value`s (and therefore `Gc` edges)
    /// — is uniquely owned. `true` for every other kind.
    ///
    /// The cycle collector inlines a non-node wrapper into every holder's
    /// child list; for a wrapper shared by N holders that over-counts its
    /// inner `Gc` edges N times, under-flowing strong counts during trial
    /// deletion. Shared wrappers are treated as external root holders instead
    /// (conservatively alive; see `value_gc::uniquely_owned`). Pre-flip the
    /// multi-field payloads were `Box`-owned (always unique); post-flip they
    /// share through one `Arc<...Box>`, so cloning any such `Value` makes the
    /// wrapper shared and this gate is what keeps `gc_trace` sound.
    pub(in crate::value) fn value_bearing_arc_payload_uniquely_owned(&self) -> bool {
        let bits = self.0.get();
        let Classified::Kind(kind) = classify(bits) else {
            return true;
        };
        /// # Safety
        /// `bits` must be a live word packed with an `Arc<T>` payload.
        #[inline]
        unsafe fn unique<T: Send + Sync + 'static>(bits: u64) -> bool {
            let a = ManuallyDrop::new(unsafe { take_arc::<T>(bits) });
            if Arc::strong_count(&a) == 1 {
                return true;
            }
            // The collector parks the holder until the box is its own again
            // (`value_gc::uniquely_owned`, #19779).
            crate::gc::note_shared_edge(&a);
            false
        }
        // SAFETY (all arms): kind-checked payload types per `payload_op`.
        unsafe {
            match kind {
                Kind::Scalar => unique::<Value>(bits),
                Kind::Capture => unique::<CaptureBox>(bits),
                Kind::VarRef => unique::<VarRefBox>(bits),
                Kind::Proxy => unique::<ProxyBox>(bits),
                Kind::GenericRange => unique::<GenericRangeBox>(bits),
                Kind::Enum => unique::<EnumBox>(bits),
                Kind::ParametricRole => unique::<ParametricRoleBox>(bits),
                Kind::CustomType => unique::<CustomTypeData>(bits),
                Kind::CustomTypeInstance => unique::<CustomTypeInstanceData>(bits),
                Kind::Mixin => unique::<MixinBox>(bits),
                Kind::RegexCaptured => unique::<crate::value::RegexClosure>(bits),
                // A deferred entry ref's root `Gc` handle lives in ONE shared
                // box however many holders cloned the word; tracing it through
                // each holder drove the root hash's trial-deletion count below
                // zero (a `%h.map({ $_ => %other{$_} })` pair value copied into
                // a merged hash).
                Kind::HashEntryRef => unique::<HashEntryRefBox>(bits),
                // Seq/Slip/Junction/LazyThunk payloads are the shared Arc
                // itself (not a box) — their existing `uniquely_owned` gates
                // in `value_gc` read the same count. Node kinds (Array, Hash,
                // Sub, ...) are real collector nodes: each holder legitimately
                // owns one edge, no gate needed.
                _ => true,
            }
        }
    }

    /// Whether this word is a Junction (any flavour) — a pure tag probe.
    /// Dispatch paths use it to gate their junction auto-threading scans
    /// without decoding `view()` (which would materialize a lazy Match).
    #[inline]
    pub(in crate::value) fn is_junction(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(
                Kind::JunctionAny | Kind::JunctionAll | Kind::JunctionOne | Kind::JunctionNone
            )
        )
    }

    /// The defining scope a code-bearing regex literal closed over, when this
    /// word is a `RegexCaptured`. A tag probe first, so the (overwhelmingly
    /// common) plain-regex and non-regex cases cost one compare.
    #[inline]
    pub(in crate::value) fn regex_closure_scope(&self) -> Option<&Arc<ValueMap>> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::RegexCaptured)) {
            return None;
        }
        // SAFETY: kind-checked above; the word is live for this borrow.
        unsafe { peek_arc::<crate::value::RegexClosure>(bits) }
            .scope
            .as_ref()
    }

    /// The defining scope's `$_` a `RegexCaptured` literal snapshotted.
    #[inline]
    pub(in crate::value) fn regex_captured_topic(&self) -> Option<&Value> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::RegexCaptured)) {
            return None;
        }
        // SAFETY: kind-checked above; the word is live for this borrow.
        unsafe { peek_arc::<crate::value::RegexClosure>(bits) }
            .topic
            .as_ref()
    }

    /// The closure payload of a `RegexCaptured` value.
    #[inline]
    pub(in crate::value) fn regex_closure_payload(&self) -> Option<&crate::value::RegexClosure> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::RegexCaptured)) {
            return None;
        }
        // SAFETY: kind-checked above; the word is live for this borrow.
        Some(unsafe { peek_arc::<crate::value::RegexClosure>(bits) })
    }

    /// The payload of a `RegexWithAdverbs` value.
    #[inline]
    pub(in crate::value) fn regex_adverbs_payload(&self) -> Option<&RegexAdverbs> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::RegexWithAdverbs)) {
            return None;
        }
        // SAFETY: kind-checked above; the word is live for this borrow.
        Some(unsafe { peek_arc::<RegexAdverbs>(bits) })
    }

    /// The never-reused id of a regex value's payload (`Regex.WHICH`); `None`
    /// for a plain synthesized `Regex`, which has no id field, and for every
    /// non-regex word.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn regex_payload_id(&self) -> Option<u64> {
        let bits = self.0.get();
        match classify(bits) {
            // SAFETY: kind-checked; the word is live for this borrow.
            Classified::Kind(Kind::RegexCaptured) => Some(
                unsafe { peek_arc::<crate::value::RegexClosure>(bits) }
                    .id
                    .get(),
            ),
            Classified::Kind(Kind::RegexWithAdverbs) => {
                Some(unsafe { peek_arc::<RegexAdverbs>(bits) }.id.get())
            }
            _ => None,
        }
    }

    /// The address of a regex value's payload allocation, or `None` for a
    /// non-regex word. A regex is a code object: every clone of one value
    /// shares the payload `Arc`, while each evaluation of a literal mints its
    /// own (`OpCode::LoadRegexClosure`), so the address is its identity for
    /// as long as the value is live.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn regex_payload_addr(&self) -> Option<usize> {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Kind(Kind::Regex | Kind::RegexWithAdverbs | Kind::RegexCaptured) => {
                Some(addr_of_payload(bits))
            }
            _ => None,
        }
    }

    /// The source-level tree carried by a transparent regex provenance value.
    #[inline]
    pub(in crate::value) fn regex_source_tree(&self) -> Option<&Arc<crate::regex_tree::RegexTree>> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::RegexCaptured)) {
            return None;
        }
        unsafe { peek_arc::<crate::value::RegexClosure>(bits) }
            .source_tree
            .as_ref()
    }

    /// The verbatim declaration text of a grammar `token`/`rule`/`regex`.
    #[inline]
    pub(in crate::value) fn regex_declared_source(&self) -> Option<&str> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::RegexCaptured)) {
            return None;
        }
        unsafe { peek_arc::<crate::value::RegexClosure>(bits) }
            .declared_source
            .as_deref()
    }

    /// The signature carried by an anonymous `token`/`regex`/`rule` term.
    #[inline]
    pub(in crate::value) fn regex_signature(&self) -> Option<&Arc<Vec<crate::ast::ParamDef>>> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::RegexCaptured)) {
            return None;
        }
        // SAFETY: kind-checked above; the word is live for this borrow.
        unsafe { peek_arc::<crate::value::RegexClosure>(bits) }
            .signature
            .as_ref()
    }

    /// An owned identity key for a regex's materialized `Signature`.
    /// Owning the `Arc` prevents a released payload address from being reused
    /// by a later, distinct regex declaration.
    #[inline]
    pub(in crate::value) fn regex_signature_cache_key(
        &self,
    ) -> Option<crate::value::signature::RegexSignatureKey> {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Kind(Kind::Regex) => {
                Some(crate::value::signature::RegexSignatureKey::Plain(unsafe {
                    clone_arc::<String>(bits)
                }))
            }
            Classified::Kind(Kind::RegexWithAdverbs) => {
                Some(crate::value::signature::RegexSignatureKey::Adverbs(
                    unsafe { clone_arc::<RegexAdverbs>(bits) },
                ))
            }
            Classified::Kind(Kind::RegexCaptured) => {
                Some(crate::value::signature::RegexSignatureKey::Closure(
                    unsafe { clone_arc::<crate::value::RegexClosure>(bits) },
                ))
            }
            _ => None,
        }
    }

    /// Whether this word is a `Proxy` — a pure tag probe (same motivation as
    /// [`Self::is_junction`]).
    #[inline]
    pub(in crate::value) fn is_proxy(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Proxy))
    }

    /// Whether this word is a `Sub` — a pure tag probe (same motivation as
    /// [`Self::is_junction`]).
    #[inline]
    pub(in crate::value) fn is_sub(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Sub))
    }

    /// Whether this word views as `ValueView::Range`, `RangeExcl`,
    /// `RangeExclStart`, `RangeExclBoth` or `GenericRange` — a tag probe.
    #[inline]
    pub(in crate::value) fn is_range_view(&self) -> bool {
        word_kind_in_mask(self.0.get(), RANGE_VIEW_KINDS)
    }

    /// The ends a generic range was written with ([`GenericRangeBox::written`]).
    // Cost: O(1).
    pub(in crate::value) fn generic_range_written(&self) -> Option<&(Value, Value)> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::GenericRange)) {
            return None;
        }
        // SAFETY: the tag says that the word holds an `Arc<GenericRangeBox>`,
        // which lives as long as the borrow of `self`.
        unsafe { peek_arc::<GenericRangeBox>(bits) }
            .written
            .as_deref()
    }

    /// Whether this word views as `ValueView::Array` — a tag probe.
    #[inline]
    pub(in crate::value) fn is_array_view(&self) -> bool {
        word_kind_in_mask(self.0.get(), ARRAY_VIEW_KINDS)
    }

    /// Whether this word views as `ValueView::Hash`, `Set`, `Bag` or `Mix`.
    #[inline]
    pub(in crate::value) fn is_associative_view(&self) -> bool {
        word_kind_in_mask(self.0.get(), ASSOCIATIVE_VIEW_KINDS)
    }

    /// Whether this word views as `ValueView::Instance` (a plain instance or
    /// a lazy `Match`) — a tag probe that, unlike `view()`, never
    /// materializes the Match.
    #[inline]
    pub(in crate::value) fn is_instance_view(&self) -> bool {
        word_kind_in_mask(self.0.get(), INSTANCE_VIEW_KINDS)
    }

    /// Whether this word is the given set flavour (`mutable` picks
    /// `SetHash`) — `ValueView::Set(_, mutable)` without the view.
    #[inline]
    pub(in crate::value) fn is_set_kind(&self, mutable: bool) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(k)
            if k == if mutable { Kind::SetMut } else { Kind::SetImm })
    }

    /// `ValueView::Bag(_, mutable)` without the view.
    #[inline]
    pub(in crate::value) fn is_bag_kind(&self, mutable: bool) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(k)
            if k == if mutable { Kind::BagMut } else { Kind::BagImm })
    }

    /// `ValueView::Mix(_, mutable)` without the view.
    #[inline]
    pub(in crate::value) fn is_mix_kind(&self, mutable: bool) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(k)
            if k == if mutable { Kind::MixMut } else { Kind::MixImm })
    }

    /// Whether this word views as `ValueView::Rat`, `FatRat` or `BigRat`.
    #[inline]
    pub(in crate::value) fn is_rational_view(&self) -> bool {
        word_kind_in_mask(self.0.get(), RATIONAL_VIEW_KINDS)
    }

    /// Whether this word is a `WeakSub` — a tag probe.
    #[inline]
    pub(in crate::value) fn is_weak_sub(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::WeakSub))
    }

    /// Whether this word is a `Capture` — a tag probe.
    #[inline]
    pub(in crate::value) fn is_capture(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Capture))
    }

    /// Whether this word is an `Instance` (not a `Mixin`) — a pure tag probe.
    #[inline]
    pub(in crate::value) fn is_instance(&self) -> bool {
        word_is_instance(self.0.get())
    }

    /// Whether this word is a string-keyed `Pair` — a pure tag probe (the
    /// named-argument scans in dispatch use it; same motivation as
    /// [`Self::is_junction`]).
    #[inline]
    pub(in crate::value) fn is_string_pair(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Pair))
    }

    /// Whether a built-in method row may be handed this word as a positional
    /// argument without the call first needing a probe the method table skips
    /// (ADR-11276 §10.5) — a pure tag probe.
    ///
    /// An allowlist, so a kind added later is refused until someone decides.
    /// Refused: a `Junction` (the call must autothread), a `Seq`/`LazyList`/
    /// `Slip` or a thunk (deferred: the call must reify it), a `Proxy`, a
    /// container or a variable reference (the call must read through it), a
    /// `Mixin` or an `Instance` (their `Str`/`ACCEPTS` may be user code), a
    /// shaped or lazy array, an itemized hash, a lazily materialized `Match`
    /// and a string-keyed `Pair` (a named argument, split off before the
    /// handler sees the arguments).
    #[inline]
    pub(in crate::value) fn is_plain_argument(&self) -> bool {
        match classify(self.0.get()) {
            Classified::Int(_) | Classified::Num(_) => true,
            Classified::Kind(kind) => matches!(
                kind,
                Kind::Str
                    | Kind::Regex
                    | Kind::RegexWithAdverbs
                    | Kind::RegexCaptured
                    | Kind::BigInt
                    | Kind::IntBoxed
                    | Kind::Rat
                    | Kind::FatRat
                    | Kind::BigRat
                    | Kind::Complex
                    | Kind::ValuePair
                    | Kind::Enum
                    | Kind::Range
                    | Kind::RangeExcl
                    | Kind::RangeExclStart
                    | Kind::RangeExclBoth
                    | Kind::GenericRange
                    | Kind::Version
                    | Kind::Capture
                    | Kind::Uni
                    | Kind::Sub
                    | Kind::Routine
                    | Kind::ArrayList
                    | Kind::ArrayArray
                    | Kind::ArrayItemList
                    | Kind::ArrayItemArray
                    | Kind::HashPlain
                    | Kind::SetImm
                    | Kind::SetMut
                    | Kind::BagImm
                    | Kind::BagMut
                    | Kind::MixImm
                    | Kind::MixMut
                    | Kind::Nil
                    | Kind::Whatever
                    | Kind::HyperWhatever
                    | Kind::Bool
                    | Kind::Package
            ),
        }
    }

    /// Whether this word is a `Pair` OR `ValuePair` — a pure tag probe.
    #[inline]
    pub(in crate::value) fn is_any_pair(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(Kind::Pair | Kind::ValuePair)
        )
    }

    /// Whether this word is a `VarRef` — a pure tag probe (the binder strips
    /// this wrapper once per parameter; same motivation as
    /// [`Self::is_junction`]).
    #[inline]
    pub(in crate::value) fn is_varref(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::VarRef))
    }

    /// The `slot` recorded on a `VarRef` word (`None` for non-VarRefs and for
    /// VarRefs whose source was not a local of the emitting frame). See
    /// `ValueRepr::VarRef::slot`.
    #[inline]
    pub(in crate::value) fn varref_slot(&self) -> Option<u32> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::VarRef)) {
            return None;
        }
        // SAFETY: the tag probe above guarantees the payload is a `VarRefBox`
        // Arc this NanBox keeps alive for the duration of the borrow.
        unsafe { peek_arc::<VarRefBox>(bits) }.slot
    }

    /// The `declared` type recorded on a `VarRef` word, `None` for a
    /// non-VarRef. See `ValueRepr::VarRef::declared`.
    // Cost: O(1) (a refcount bump for a resolved type).
    #[inline]
    pub(in crate::value) fn varref_declared(&self) -> Option<crate::value::VarRefDeclared> {
        let bits = self.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::VarRef)) {
            return None;
        }
        // SAFETY: the tag probe above guarantees the payload is a `VarRefBox`
        // Arc this NanBox keeps alive for the duration of the borrow.
        Some(unsafe { peek_arc::<VarRefBox>(bits) }.declared.clone())
    }

    /// Whether this word is a `ContainerRef` — a pure tag probe (checked on
    /// every `GetLocal`; same motivation as [`Self::is_junction`]).
    #[inline]
    pub(in crate::value) fn is_container_ref(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(
                Kind::ContainerRef
                    | Kind::ContainerRefItemized
                    | Kind::ContainerRefBoundItemized
                    | Kind::ContainerRefBoundDecont
            )
        )
    }

    /// Whether this word is an itemized `ContainerRef` holder. This is a pure
    /// tag probe; the shared cell payload is identical to the plain flavour.
    #[inline]
    pub(in crate::value) fn is_container_ref_itemized(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(Kind::ContainerRefItemized)
        )
    }

    /// An itemized `:=` holder, whose stores keep the alias alive.
    #[inline]
    pub(in crate::value) fn is_container_ref_bound_itemized(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(Kind::ContainerRefBoundItemized)
        )
    }

    /// A `$` name's `:=` holder over a non-Scalar container (ADR-0097 §18).
    #[inline]
    pub(in crate::value) fn is_container_ref_bound_decont(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(Kind::ContainerRefBoundDecont)
        )
    }

    /// Whether this word is an enum member — a pure tag probe (asked at the
    /// front of every method-call site).
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn is_enum(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Enum))
    }

    /// Whether this word is a `HashEntryRef` — a pure tag probe (checked on
    /// every `GetLocal`).
    #[inline]
    pub(in crate::value) fn is_hash_entry_ref(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::HashEntryRef))
    }

    /// Whether this word is a `LazyThunk` — a pure tag probe (checked on
    /// every `GetLocal`).
    #[inline]
    pub(in crate::value) fn is_lazy_thunk(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::LazyThunk))
    }

    /// Whether this word is a `Package` type object — a pure tag probe.
    #[inline]
    pub(in crate::value) fn is_package(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Package))
    }

    /// The symbol of a `Package` word (a type object), from the tag and the
    /// inline payload alone -- what `ValueView::Package` carries.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn package_symbol(&self) -> Option<Symbol> {
        let bits = self.0.get();
        matches!(classify(bits), Classified::Kind(Kind::Package))
            .then(|| Symbol::from_id(inline_payload(bits)))
    }

    /// Whether this word is a `Str` — a pure tag probe (never flattens a
    /// strand list, unlike [`Self::as_str`]).
    #[inline]
    pub(in crate::value) fn is_str(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Str))
    }

    /// Whether this word is a `Mixin` — a pure tag probe.
    #[inline]
    pub(in crate::value) fn is_mixin(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Mixin))
    }

    /// Whether this word is a scalar leaf no container walk can descend into:
    /// an `Int`, a `Num`, a `Str`, a `Bool`, `Nil` or a type object. A pure
    /// tag probe; a `false` here says nothing (the caller then looks closer).
    #[inline]
    pub(in crate::value) fn is_scalar_leaf(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Int(_)
                | Classified::Num(_)
                | Classified::Kind(Kind::Str | Kind::Bool | Kind::Nil | Kind::Package)
        )
    }

    /// How `flat`'s instance scan must treat this word, from the tag alone:
    /// `Some(true)` an `Instance` or `Mixin` (it may be `Iterable`),
    /// `Some(false)` a word `flat` never descends into or asks, `None` a plain
    /// `List` or a `Slip`, whose elements the scan has to look at. The common
    /// scalar element is one tag compare, where decoding a [`ValueView`] per
    /// element cost ~14 ns (`List.flat`'s scan over 1M Ints, #15962).
    #[inline]
    pub(in crate::value) fn flat_scan_class(&self) -> Option<bool> {
        match classify(self.0.get()) {
            Classified::Kind(Kind::Instance | Kind::Mixin) => Some(true),
            Classified::Kind(
                Kind::ArrayList
                | Kind::Slip
                | Kind::SlipItemized
                | Kind::SlipShared
                | Kind::SlipSharedItemized
                | Kind::LazyList,
            ) => None,
            _ => Some(false),
        }
    }

    /// Whether this word is a `Scalar` item — a pure tag probe.
    #[inline]
    pub(in crate::value) fn is_scalar_item(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Scalar))
    }

    /// Whether this word is a `Seq` — a pure tag probe.
    #[inline]
    pub(in crate::value) fn is_seq(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::Seq))
    }

    /// Whether this word holds a `SeqBody`: a `Seq`, a `HyperSeq` or a `RaceSeq`.
    // Cost: O(1), a tag probe.
    #[inline]
    pub(in crate::value) fn holds_seq_body(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(Kind::Seq | Kind::HyperSeq | Kind::RaceSeq)
        )
    }

    /// The [`crate::value::DispatchShape`] of this word, or `None` when the
    /// receiver is not one of the plain shapes the zero-argument native
    /// dispatch table covers — a pure tag probe (see [`Self::is_seq`]).
    ///
    /// `ArrayShaped` and `ArrayLazy` are excluded on purpose: a shaped array
    /// and a lazy one both have arms of their own further down the cascade
    /// (`.elems` on a lazy array is `X::Cannot::Lazy`, not a count), so they
    /// are not interchangeable with a plain one. `HashItemized` is excluded
    /// for the same reason — the itemized tag is what `.raku` reads to print
    /// the `$` sigil.
    #[inline]
    pub(in crate::value) fn dispatch_shape(&self) -> Option<crate::value::DispatchShape> {
        use crate::value::DispatchShape;
        match classify(self.0.get()) {
            Classified::Kind(Kind::ArrayList | Kind::ArrayItemList) => Some(DispatchShape::List),
            Classified::Kind(Kind::ArrayArray | Kind::ArrayItemArray) => {
                // SAFETY: both kinds carry a Gc<ArrayData>, live for `&self`.
                let data = unsafe { peek_gc::<ArrayData>(self.0.get()) };
                (!data.is_lazy()).then_some(DispatchShape::Array)
            }
            Classified::Kind(Kind::HashPlain) => Some(DispatchShape::Hash),
            Classified::Kind(Kind::Str) => Some(DispatchShape::Str),
            Classified::Num(_) => Some(DispatchShape::Num),
            Classified::Int(_) | Classified::Kind(Kind::IntBoxed | Kind::BigInt) => {
                Some(DispatchShape::Int)
            }
            Classified::Kind(Kind::Rat) => Some(DispatchShape::Rat),
            Classified::Kind(Kind::FatRat) => Some(DispatchShape::FatRat),
            // One `BigRat` kind carries both big-component rationals; the box's
            // flag says which type it is.
            Classified::Kind(Kind::BigRat) if self.is_bigfatrat() => Some(DispatchShape::FatRat),
            Classified::Kind(Kind::BigRat) => Some(DispatchShape::Rat),
            Classified::Kind(Kind::Complex) => Some(DispatchShape::Complex),
            Classified::Kind(Kind::Bool) => Some(DispatchShape::Bool),
            Classified::Kind(
                Kind::Range
                | Kind::RangeExcl
                | Kind::RangeExclStart
                | Kind::RangeExclBoth
                | Kind::GenericRange,
            ) => Some(DispatchShape::Range),
            Classified::Kind(Kind::Pair | Kind::ValuePair) => Some(DispatchShape::Pair),
            Classified::Kind(Kind::Capture) => Some(DispatchShape::Capture),
            Classified::Kind(Kind::Version) => Some(DispatchShape::Version),
            Classified::Kind(Kind::Uni) => Some(DispatchShape::Uni),
            Classified::Kind(Kind::SetImm) => Some(DispatchShape::Set),
            Classified::Kind(Kind::SetMut) => Some(DispatchShape::SetHash),
            Classified::Kind(Kind::BagImm) => Some(DispatchShape::Bag),
            Classified::Kind(Kind::BagMut) => Some(DispatchShape::BagHash),
            Classified::Kind(Kind::MixImm) => Some(DispatchShape::Mix),
            Classified::Kind(Kind::MixMut) => Some(DispatchShape::MixHash),
            // A regex match that is not a grammar cursor (whose class is the
            // grammar's own and may override any `Match` method). A tag probe
            // and one field read: the match is not materialized.
            Classified::Kind(Kind::Match) => {
                // SAFETY: Match words carry a `Gc<MatchNode>`.
                let node = unsafe { peek_gc::<MatchNode>(self.0.get()) };
                node.is_plain().then_some(DispatchShape::Match)
            }
            // The value kinds of the runtime's own classes, which have opaque
            // shapes (`DispatchShape::is_opaque`).
            Classified::Kind(Kind::Promise) => Some(DispatchShape::Promise),
            Classified::Kind(Kind::Channel) => Some(DispatchShape::Channel),
            Classified::Kind(Kind::HyperSeq) => Some(DispatchShape::HyperSeq),
            Classified::Kind(Kind::RaceSeq) => Some(DispatchShape::RaceSeq),
            Classified::Kind(Kind::Enum) => {
                // SAFETY: Enum words carry an `Arc<EnumBox>`.
                let e = unsafe { peek_arc::<EnumBox>(self.0.get()) };
                Some(match &e.value {
                    crate::value::EnumValue::Int(_) => DispatchShape::EnumNumeric,
                    crate::value::EnumValue::Str(_) => DispatchShape::EnumStringy,
                    // Any number answers a numeric enum's methods.
                    // Allomorphs share its one method, `Str`.
                    value
                        if matches!(
                            value.marker_role(),
                            Some("NumericEnumeration" | "NumericStringyEnumeration")
                        ) =>
                    {
                        DispatchShape::EnumNumeric
                    }
                    crate::value::EnumValue::Generic(_) => DispatchShape::EnumGeneric,
                })
            }
            Classified::Kind(Kind::RakuAst) => Some(DispatchShape::RakuAstNode),
            // A built-in class's own instance: its class name is the shape's.
            // A user subclass has another name, so it has none.
            Classified::Kind(Kind::Instance | Kind::InstanceItemized) => {
                let bits = self.0.get();
                // SAFETY: Instance words carry a `Gc<InstanceAttrs>`.
                let attrs = unsafe { peek_gc::<InstanceAttrs>(bits) };
                let class = attrs.class_name();
                // One class, two shapes: a built-in iterator's is decoded from
                // its attributes (`dispatch_shape/iterator_kind.rs`).
                if class == crate::symbol::wk::iterator_class() {
                    let map = attrs.as_map();
                    return Some(crate::value::iterator_shape_of(|key| map.get(key)));
                }
                DispatchShape::from_instance_class(class)
            }
            _ => None,
        }
    }

    /// [`crate::value::DispatchShape::Seq`] when this word is a settled, plain
    /// `Seq` (see [`crate::value::SeqBody::is_settled_for_rows`]); a tag probe and
    /// one lock read. Not part of [`Self::dispatch_shape`]: only the entries that
    /// run after the Seq consumption step ask for it.
    #[inline]
    pub(in crate::value) fn settled_seq_shape(&self) -> Option<crate::value::DispatchShape> {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Kind(Kind::Seq) => {
                // SAFETY: Seq words carry an `Arc<SeqBody>`.
                let body = unsafe { peek_arc::<crate::value::SeqBody>(bits) };
                body.is_settled_for_rows()
                    .then_some(crate::value::DispatchShape::Seq)
            }
            _ => None,
        }
    }

    /// The [`crate::value::DispatchShape`] of the built-in type a type object
    /// (`Package("Int")`) stands for, or `None` for anything else — a user
    /// class's type object has no shape. A pure tag probe for everything but
    /// a `Package`, whose name is looked up.
    #[inline]
    pub(in crate::value) fn type_object_shape(&self) -> Option<crate::value::DispatchShape> {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Kind(Kind::Package) => {
                let sym = crate::symbol::Symbol::from_id(inline_payload(bits));
                // A shape whose values answer on their payload has a type object
                // with none (`Format`): it is an ordinary type object.
                crate::value::DispatchShape::from_type_symbol(sym)
                    .filter(|shape| !shape.answers_on_payload())
            }
            _ => None,
        }
    }

    /// Whether this word is a `LazyList` — a pure tag probe.
    #[inline]
    pub(in crate::value) fn is_lazy_list(&self) -> bool {
        matches!(classify(self.0.get()), Classified::Kind(Kind::LazyList))
    }

    /// Whether this word is a value that a plain `$x = ...` scalar store can
    /// take through the narrow path in `exec_set_local_op_inner` — i.e. it is
    /// NOT one of the kinds that store has to unwrap, reshape or record on the
    /// way in (a `:=` source wrapper, a Proxy to FETCH through, a lazy sequence
    /// to itemize, a shared cell to decontainerize, a thunk that marks the
    /// variable readonly, or the `Nil` that resets an untyped scalar to `Any`).
    ///
    /// A pure tag probe, for the same reason as
    /// [`Self::needs_element_itemization`]: it runs before anything else on the
    /// hottest write path in the VM, and `view()` on a lazy `Match` would force
    /// the match (ADR-0016 P5).
    #[inline]
    pub(in crate::value) fn is_plain_scalar_store_payload(&self) -> bool {
        !word_kind_in_mask(self.0.get(), IS_PLAIN_SCALAR_STORE_PAYLOAD_KINDS)
    }

    /// Whether this word is certainly not, and cannot stand for, an `Array` or
    /// `Hash`: an `Int`/`Num`/`Str`/`Bool`, another numeric kind, a type object,
    /// a pair, a range or an object instance (an `IterationBuffer`, a user
    /// object: the share lane tests the value's own kind, and an instance is
    /// never an `Array`/`Hash` one, whatever it does or wraps). Such a value
    /// never takes the `$s = $src` array-share lane, which only fires when the
    /// stored value derefs to an `Array`/`Hash`.
    ///
    /// An allowlist on purpose. A wrapper (`ContainerRef`, `Proxy`,
    /// `HashEntryRef`, `Scalar`, a thunk, ...) can resolve to an aggregate,
    /// and a kind added later must not be presumed scalar, so anything not
    /// named here answers `false` and keeps the share check.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn is_never_array_share_source(&self) -> bool {
        !word_has_kind_page(self.0.get())
            || word_kind_in_mask(self.0.get(), IS_NEVER_ARRAY_SHARE_SOURCE_KINDS)
    }

    /// Whether a `$` scalar store keeps this word exactly as it is: it is not
    /// an aggregate, wrapper, range or lazy value, so the store's itemization
    /// (`Interpreter::itemize_scalar_store_value`) returns it unchanged and it
    /// cannot be an identity re-store of an array. An allowlist, for the same
    /// reason as [`Self::is_never_array_share_source`].
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn is_inert_scalar_store_payload(&self) -> bool {
        !word_has_kind_page(self.0.get())
            || word_kind_in_mask(self.0.get(), IS_INERT_SCALAR_STORE_PAYLOAD_KINDS)
    }

    /// Whether a local slot holding this word can be overwritten outright by a
    /// plain scalar store. The three write-through holders cannot: a
    /// `ContainerRef` stores into its shared cell, a `Proxy` runs its `STORE`,
    /// and a `HashEntryRef` materializes its phantom entry. A pure tag probe,
    /// for the same reason as [`Self::is_plain_scalar_store_payload`].
    #[inline]
    pub(in crate::value) fn is_plain_scalar_store_slot(&self) -> bool {
        !word_kind_in_mask(self.0.get(), IS_PLAIN_SCALAR_STORE_SLOT_KINDS)
    }

    /// Whether a local slot holding this word can be handed to the stack by
    /// the `GetLocal` fast path with nothing further to do (#8332). Excludes
    /// exactly the kinds `exec_get_local_op_inner`'s tail still inspects after
    /// it has cloned the slot: the three write-through holders plus the two
    /// lazily-resolved carriers and `Nil` (whose arm runs the shared-store
    /// probe and the undeclared-variable check). A pure tag probe, for the same
    /// reason as [`Self::is_plain_scalar_store_payload`].
    #[inline]
    pub(in crate::value) fn is_plain_local_read(&self) -> bool {
        !word_kind_in_mask(self.0.get(), IS_PLAIN_LOCAL_READ_KINDS)
    }

    /// Whether this word is one of the kinds ADR-0040's element store itemizes
    /// (`Value::needs_element_itemization`) — a tag probe, plus one read of an
    /// object's layout.
    ///
    /// It must stay a tag probe: the store-side scans call it on every element
    /// of a freshly built aggregate, and `view()` on a lazy `Match` *forces*
    /// the match (ADR-0016 P5), so deciding this through a view would
    /// materialize every capture a regex ever produced.
    #[inline]
    pub(in crate::value) fn needs_element_itemization(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(
                // `List`/`Array` only: the itemized kinds are already there,
                // and `ArrayKind::itemize()` is a no-op on `Shaped`/`Lazy`.
                Kind::ArrayList
                    | Kind::ArrayArray
                    // `HashItemized` is already itemized.
                    | Kind::HashPlain
                    | Kind::Seq
                    | Kind::Range
                    | Kind::RangeExcl
                    | Kind::RangeExclStart
                    | Kind::RangeExclBoth
                    | Kind::GenericRange
            )
        ) || (word_is_kind(self.0.get(), Kind::Instance) && self.is_iterable_instance())
    }

    /// Whether this word could possibly be, or be hiding, a list that
    /// `Interpreter::list_str_needs_interpreter` would have to scan — the list
    /// kinds themselves plus the three wrappers that scan looks through
    /// (`with_deref`'s `ContainerRef`/`ContainerView`, `deref_container`'s
    /// `HashEntryRef` read-through, and `descalarize`'s `Scalar`).
    ///
    /// It must stay a tag probe. The scan runs on every `~`/`eq` operand and
    /// every interpolated value, and its first step clones through
    /// `deref_container`; a plain `Int` or `Str` operand has to reject here,
    /// before paying for that clone. The rest of that operand coercion
    /// (`exec_string_concat_op`) is written to the same rule.
    #[inline]
    pub(in crate::value) fn may_hide_a_stringifiable_list(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(
                Kind::ArrayList
                    | Kind::ArrayArray
                    | Kind::ArrayItemList
                    | Kind::ArrayItemArray
                    | Kind::ArrayShaped
                    | Kind::ArrayItemShaped
                    | Kind::ArrayLazy
                    | Kind::VmArray
                    | Kind::VmIterBuf
                    | Kind::Slip
                    | Kind::SlipItemized
                    | Kind::SlipShared
                    | Kind::SlipSharedItemized
                    | Kind::Seq
                    | Kind::HyperSeq
                    | Kind::RaceSeq
                    | Kind::ContainerRef
                    | Kind::ContainerRefItemized
                    | Kind::ContainerRefBoundItemized
                    | Kind::ContainerRefBoundDecont
                    | Kind::ContainerView
                    | Kind::HashEntryRef
                    | Kind::Scalar
            )
        )
    }

    /// Whether this is a `Pair` or a plain `Hash`, the aggregates whose
    /// element containers a string context renders but that
    /// `may_hide_a_stringifiable_list` does not cover. A pure tag probe.
    #[inline]
    pub(in crate::value) fn is_pair_or_hash(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Kind(Kind::Pair | Kind::ValuePair | Kind::HashPlain | Kind::HashItemized)
        )
    }

    /// The `MatchNode` pointee if this is a lazy `Match`. The non-forcing
    /// probe behind the seam accessors' fast paths.
    #[inline]
    pub(in crate::value) fn as_match_node(&self) -> Option<&MatchNode> {
        let bits = self.0.get();
        match classify(bits) {
            // SAFETY: Match words carry a Gc<MatchNode>.
            Classified::Kind(Kind::Match) => Some(unsafe { peek_gc::<MatchNode>(bits) }),
            _ => None,
        }
    }

    /// A weak handle to the `MatchNode` if this is a lazy `Match`, for a
    /// capture node's `MatchMemo` (ADR-11404).
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn match_node_weak(&self) -> Option<crate::gc::WeakGc<MatchNode>> {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Kind(Kind::Match) => {
                // SAFETY: Match words carry a Gc<MatchNode>; the handle is
                // wrapped in ManuallyDrop so the word keeps its reference.
                let g = ManuallyDrop::new(unsafe { take_gc::<MatchNode>(bits) });
                Some(crate::gc::Gc::downgrade(&g))
            }
            _ => None,
        }
    }

    /// The erased GC node handle if this is a lazy `Match` — for `gc_trace`,
    /// which must not go through `view()` (that would materialize the match
    /// during a collect).
    #[inline]
    pub(in crate::value) fn match_node_erased(&self) -> Option<crate::gc::ErasedGc> {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Kind(Kind::Match) => {
                // SAFETY: Match words carry a Gc<MatchNode>; the handle is
                // wrapped in ManuallyDrop so the word keeps its reference.
                let g = ManuallyDrop::new(unsafe { take_gc::<MatchNode>(bits) });
                Some(g.erased())
            }
            _ => None,
        }
    }

    /// The erased Pair payload node if this is a Pair or ValuePair. Pair is a
    /// real Gc node because `nqp::bindattr` mutates its shared slots.
    #[inline]
    pub(in crate::value) fn pair_node_erased(&self) -> Option<crate::gc::ErasedGc> {
        let bits = self.0.get();
        match classify(bits) {
            Classified::Kind(Kind::Pair | Kind::ValuePair) => {
                // SAFETY: both Pair kinds carry a Gc<PairData>; the handle is
                // wrapped in ManuallyDrop so the word keeps its reference.
                let g = ManuallyDrop::new(unsafe { take_gc::<PairData>(bits) });
                Some(g.erased())
            }
            _ => None,
        }
    }

    /// A representation-variant tag for `same_variant`: collapses the kind
    /// space back onto `ValueRepr` discriminants (all six Array kinds are one
    /// variant, IntBoxed is Int, the four Junction kinds are one, etc.).
    #[inline]
    pub(in crate::value) fn variant_tag(&self) -> u8 {
        match classify(self.0.get()) {
            Classified::Int(_) => VARIANT_INT,
            Classified::Num(_) => VARIANT_NUM,
            Classified::Kind(kind) => match kind {
                Kind::IntBoxed => VARIANT_INT,
                Kind::ArrayList
                | Kind::ArrayArray
                | Kind::ArrayItemList
                | Kind::ArrayItemArray
                | Kind::ArrayShaped
                | Kind::ArrayItemShaped
                | Kind::ArrayLazy
                | Kind::VmArray
                | Kind::VmIterBuf => VARIANT_ARRAY,
                Kind::HashPlain | Kind::HashItemized | Kind::VmHash => VARIANT_HASH,
                // Both Slip tags view as `ValueView::Slip`, so a variant
                // comparison must not split them (as it must not split the
                // two Hash tags).
                Kind::Slip | Kind::SlipItemized | Kind::SlipShared | Kind::SlipSharedItemized => {
                    VARIANT_KIND_BASE + Kind::Slip as u8
                }
                Kind::ContainerRef
                | Kind::ContainerRefItemized
                | Kind::ContainerRefBoundItemized
                | Kind::ContainerRefBoundDecont => VARIANT_KIND_BASE + Kind::ContainerRef as u8,
                Kind::SetImm | Kind::SetMut => VARIANT_SET,
                Kind::BagImm | Kind::BagMut => VARIANT_BAG,
                Kind::MixImm | Kind::MixMut => VARIANT_MIX,
                Kind::JunctionAny | Kind::JunctionAll | Kind::JunctionOne | Kind::JunctionNone => {
                    VARIANT_JUNCTION
                }
                // A lazy Match presents as an Instance through `view()`, so
                // variant comparisons group it with Instance.
                Kind::Match | Kind::InstanceItemized => VARIANT_KIND_BASE + Kind::Instance as u8,
                other => VARIANT_KIND_BASE + other as u8,
            },
        }
    }
}

const VARIANT_INT: u8 = 0;
const VARIANT_NUM: u8 = 1;
const VARIANT_ARRAY: u8 = 2;
const VARIANT_HASH: u8 = 3;
const VARIANT_SET: u8 = 4;
const VARIANT_BAG: u8 = 5;
const VARIANT_MIX: u8 = 6;
const VARIANT_JUNCTION: u8 = 7;
/// Every kind not collapsed above maps 1:1; offset past the collapsed tags.
const VARIANT_KIND_BASE: u8 = 8;

/// # Safety
/// `bits` must be a live kind word of kind `kind`, borrowed for `'a`.
unsafe fn view_kind<'a>(kind: Kind, bits: u64) -> ValueView<'a> {
    // SAFETY (all arms): kind-checked payload types, same mapping as
    // `payload_op` / `decode_kind`.
    unsafe {
        match kind {
            Kind::Str => ValueView::Str(arc_guard(bits)),
            Kind::Regex => ValueView::Regex(arc_guard(bits)),
            Kind::BigInt => ValueView::BigInt(arc_guard(bits)),
            Kind::IntBoxed => ValueView::Int(*peek_arc::<i64>(bits)),
            Kind::Seq => ValueView::Seq(arc_guard(bits)),
            Kind::HyperSeq => ValueView::HyperSeq(arc_guard(bits)),
            Kind::RaceSeq => ValueView::RaceSeq(arc_guard(bits)),
            Kind::Slip | Kind::SlipItemized => ValueView::Slip(SlipItems::Owned(arc_guard(bits))),
            Kind::SlipShared | Kind::SlipSharedItemized => {
                ValueView::Slip(SlipItems::Shared(gc_guard(bits)))
            }
            Kind::JunctionAny | Kind::JunctionAll | Kind::JunctionOne | Kind::JunctionNone => {
                ValueView::Junction {
                    kind: match kind {
                        Kind::JunctionAny => JunctionKind::Any,
                        Kind::JunctionAll => JunctionKind::All,
                        Kind::JunctionOne => JunctionKind::One,
                        _ => JunctionKind::None,
                    },
                    values: arc_guard(bits),
                }
            }
            Kind::Mixin => {
                let b = peek_arc::<MixinBox>(bits);
                ValueView::Mixin(&b.0, &b.1)
            }
            Kind::Scalar => ValueView::Scalar(peek_arc::<Value>(bits)),
            Kind::LazyThunk => ValueView::LazyThunk(arc_guard(bits)),
            Kind::Uni => ValueView::Uni(peek_gc::<UniData>(bits)),
            Kind::RakuAst => ValueView::RakuAst(peek_arc::<crate::rakuast::RakuAstNode>(bits)),
            Kind::RegexWithAdverbs => ValueView::RegexWithAdverbs(peek_arc::<RegexAdverbs>(bits)),
            // Deliberately views as a plain Regex: the captured scope is
            // invisible to every regex consumer, and only the match entry
            // points probe the repr for it (`Value::regex_closure_scope`).
            Kind::RegexCaptured => ValueView::Regex(RefGuard::borrowed(
                &peek_arc::<crate::value::RegexClosure>(bits).pattern,
            )),
            Kind::CustomType => ValueView::CustomType(peek_arc::<CustomTypeData>(bits)),
            Kind::CustomTypeInstance => {
                ValueView::CustomTypeInstance(peek_arc::<CustomTypeInstanceData>(bits))
            }
            Kind::Range => {
                let p = peek_arc::<I64Pair>(bits);
                ValueView::Range(p.0, p.1)
            }
            Kind::RangeExcl => {
                let p = peek_arc::<I64Pair>(bits);
                ValueView::RangeExcl(p.0, p.1)
            }
            Kind::RangeExclStart => {
                let p = peek_arc::<I64Pair>(bits);
                ValueView::RangeExclStart(p.0, p.1)
            }
            Kind::RangeExclBoth => {
                let p = peek_arc::<I64Pair>(bits);
                ValueView::RangeExclBoth(p.0, p.1)
            }
            Kind::Rat => {
                let p = peek_arc::<I64Pair>(bits);
                ValueView::Rat(p.0, p.1)
            }
            Kind::FatRat => {
                let p = peek_arc::<I64Pair>(bits);
                ValueView::FatRat(p.0, p.1)
            }
            Kind::BigRat => {
                let b = peek_arc::<BigRatBox>(bits);
                ValueView::BigRat(&b.0, &b.1)
            }
            Kind::Complex => {
                let p = peek_arc::<F64Pair>(bits);
                ValueView::Complex(p.0, p.1)
            }
            Kind::Pair => {
                let p = peek_gc::<PairData>(bits);
                match &p.key {
                    PairKey::String(key) => ValueView::Pair(key, &p.value),
                    PairKey::Shared(body) => ValueView::Pair(body.flat_string(), &p.value),
                    PairKey::Value(key) => ValueView::ValuePair(key, &p.value),
                }
            }
            Kind::ValuePair => {
                let p = peek_gc::<PairData>(bits);
                match &p.key {
                    PairKey::String(key) => ValueView::Pair(key, &p.value),
                    PairKey::Shared(body) => ValueView::Pair(body.flat_string(), &p.value),
                    PairKey::Value(key) => ValueView::ValuePair(key, &p.value),
                }
            }
            Kind::Enum => {
                let e = peek_arc::<EnumBox>(bits);
                ValueView::Enum {
                    enum_type: e.enum_type,
                    key: e.key,
                    value: &e.value,
                    index: e.index,
                }
            }
            Kind::GenericRange => {
                let g = peek_arc::<GenericRangeBox>(bits);
                ValueView::GenericRange {
                    start: &g.start,
                    end: &g.end,
                    excl_start: g.excl_start,
                    excl_end: g.excl_end,
                }
            }
            Kind::Version => {
                let v = peek_arc::<VersionBox>(bits);
                ValueView::Version {
                    parts: &v.parts,
                    plus: v.plus,
                    minus: v.minus,
                    text: v.text.as_deref(),
                }
            }
            Kind::Capture => {
                let c = peek_arc::<CaptureBox>(bits);
                ValueView::Capture {
                    positional: &c.positional,
                    named: &c.named,
                }
            }
            Kind::VarRef => {
                let r = peek_arc::<VarRefBox>(bits);
                ValueView::VarRef {
                    name: r.name,
                    value: &r.value,
                    index: r.index,
                }
            }
            Kind::Proxy => {
                let p = peek_arc::<ProxyBox>(bits);
                ValueView::Proxy {
                    fetcher: &p.fetcher,
                    storer: &p.storer,
                    subclass: &p.subclass,
                    decontainerized: p.decontainerized,
                    var_object: p.var_object,
                }
            }
            Kind::ParametricRole => {
                let p = peek_arc::<ParametricRoleBox>(bits);
                ValueView::ParametricRole {
                    base_name: p.base_name,
                    type_args: &p.type_args,
                }
            }
            Kind::Routine => {
                let r = peek_arc::<RoutineBox>(bits);
                ValueView::Routine {
                    package: r.package,
                    name: r.name,
                    is_regex: r.is_regex,
                    captured_regex: r.captured_regex.as_ref(),
                }
            }
            Kind::HashEntryRef => {
                let h = peek_arc::<HashEntryRefBox>(bits);
                ValueView::HashEntryRef {
                    root: &h.root,
                    path: &h.path,
                    eager: h.eager,
                }
            }
            Kind::Sub => ValueView::Sub(gc_guard(bits)),
            Kind::WeakSub => {
                ValueView::WeakSub(RefGuard::from_reconstructed(take_weak::<SubData>(bits)))
            }
            Kind::LazyList => ValueView::LazyList(gc_guard(bits)),
            Kind::ContainerRef
            | Kind::ContainerRefItemized
            | Kind::ContainerRefBoundItemized
            | Kind::ContainerRefBoundDecont => ValueView::ContainerRef(gc_guard(bits)),
            Kind::ContainerView => ValueView::ContainerView(gc_guard(bits)),
            Kind::Promise => ValueView::Promise(RefGuard::from_reconstructed(SharedPromise {
                inner: take_gc(bits),
            })),
            Kind::Channel => ValueView::Channel(RefGuard::from_reconstructed(SharedChannel {
                inner: take_gc(bits),
            })),
            Kind::Instance | Kind::InstanceItemized => {
                let attrs = peek_gc::<InstanceAttrs>(bits);
                ValueView::Instance {
                    class_name: attrs.class_name(),
                    attributes: gc_guard(bits),
                    id: attrs.id,
                }
            }
            Kind::Match => {
                // A lazy Match presents as an Instance: force (and memoize)
                // the one-level materialization. Non-forcing readers use the
                // seam accessors / `as_match_node` instead of `view()`.
                let node = peek_gc::<MatchNode>(bits);
                ValueView::Instance {
                    class_name: node.cursor_class(),
                    attributes: RefGuard::borrowed(node.force_attrs()),
                    id: node.id,
                }
            }
            Kind::ArrayList => ValueView::Array(gc_guard(bits), ArrayKind::List),
            // Another holder of the node may have stored an endless list into it
            // (#23822): the node, not the word, says whether the array is lazy.
            Kind::ArrayArray => {
                let data = gc_guard::<ArrayData>(bits);
                let kind = data.held_kind(ArrayKind::Array);
                ValueView::Array(data, kind)
            }
            Kind::ArrayItemList => ValueView::Array(gc_guard(bits), ArrayKind::ItemList),
            Kind::ArrayItemArray => {
                let data = gc_guard::<ArrayData>(bits);
                let kind = data.held_kind(ArrayKind::ItemArray);
                ValueView::Array(data, kind)
            }
            Kind::ArrayShaped => ValueView::Array(gc_guard(bits), ArrayKind::Shaped),
            Kind::ArrayItemShaped => ValueView::Array(gc_guard(bits), ArrayKind::ItemShaped),
            // A handle packed while the array's lazy tail lived still says
            // `Lazy`; once the tail is exhausted the array is eager and views
            // as a plain `Array` (ADR-19760).
            Kind::ArrayLazy => {
                let data = gc_guard::<ArrayData>(bits);
                let kind = data.held_kind(ArrayKind::Lazy);
                ValueView::Array(data, kind)
            }
            // ADR-12666: a raw VM collection views as the high-level `List` /
            // `Hash` over the same node, so every native builtin sees it the
            // way Rakudo's argument binder would hand it over (hllized). The
            // raw identity is read through `Value::is_vm_array`/`is_vm_hash`.
            Kind::VmArray | Kind::VmIterBuf => ValueView::Array(gc_guard(bits), ArrayKind::List),
            Kind::VmHash => ValueView::Hash(gc_guard(bits)),
            Kind::BufStorage => ValueView::BufStorage(gc_guard(bits)),
            Kind::HashPlain | Kind::HashItemized => ValueView::Hash(gc_guard(bits)),
            Kind::SetImm => ValueView::Set(gc_guard(bits), false),
            Kind::SetMut => ValueView::Set(gc_guard(bits), true),
            Kind::BagImm => ValueView::Bag(gc_guard(bits), false),
            Kind::BagMut => ValueView::Bag(gc_guard(bits), true),
            Kind::MixImm => ValueView::Mix(gc_guard(bits), false),
            Kind::MixMut => ValueView::Mix(gc_guard(bits), true),
            Kind::Nil => ValueView::Nil,
            Kind::Whatever => ValueView::Whatever,
            Kind::HyperWhatever => ValueView::HyperWhatever,
            Kind::Bool => ValueView::Bool(inline_payload(bits) != 0),
            Kind::Package => ValueView::Package(Symbol::from_id(inline_payload(bits))),
        }
    }
}

impl crate::value::Value {
    /// A value holding the shared RakuAST `node`: every holder of the value
    /// and of `node` sees the same node.
    // Cost: O(1).
    #[inline]
    pub fn rakuast_shared(node: Arc<crate::rakuast::RakuAstNode>) -> Self {
        crate::value::Value(NanBox(super::pack_arc(Kind::RakuAst, node)))
    }

    /// The shared node of a RakuAST value.
    // Cost: O(1).
    #[inline]
    pub fn rakuast_arc(&self) -> Option<Arc<crate::rakuast::RakuAstNode>> {
        let bits = self.0.0.get();
        if !matches!(classify(bits), Classified::Kind(Kind::RakuAst)) {
            return None;
        }
        // SAFETY: a RakuAST-kind word owns an `Arc<RakuAstNode>` payload,
        // live while `self` is borrowed; `clone_arc` takes a new reference.
        Some(unsafe { clone_arc::<crate::rakuast::RakuAstNode>(bits) })
    }
}
