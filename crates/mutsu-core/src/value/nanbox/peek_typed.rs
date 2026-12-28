//! Typed single-variant peeks: one tag test and a payload reinterpret, where
//! `view()` calls the out-of-line `view_kind` decode, builds the whole
//! [`ValueView`] enum and leaves the caller to match it again.
//!
//! Each accessor here returns exactly the payload the matching `ValueView`
//! variant would carry, for exactly the kinds `view_kind` maps to that
//! variant, so `if let ValueView::X(p) = v.view()` and `if let Some(p) =
//! v.as_x()` are interchangeable. The callers converted to them are the hot
//! ones a profile names: on `bench-json-fast-encode` one warm workload made
//! ~1.15M `view_kind` calls (13.8 Ir each, plus the caller's re-match), most
//! of them asking one yes/no question of the tag.

use super::peek::{gc_guard, peek_gc};
use super::*;

/// The `word & KIND_TAG_MASK` pattern of kind `k` (page bits + subkind bits).
#[inline(always)]
const fn kind_pattern(k: Kind) -> u64 {
    word_for_kind(k, 0).get()
}

/// Page and subkind bits: the part of a word that names its kind.
const KIND_TAG_MASK: u64 = (0xFFFF << TAG_SHIFT) | SUB_MASK;

/// Whether word `bits` is exactly kind `k`: one masked compare. A small Int
/// (page 1) or a Num (pages 2..=0xFFF2) never carries a kind page, so it can
/// never match.
// Cost: O(1).
#[inline(always)]
pub(super) const fn word_is_kind(bits: u64, k: Kind) -> bool {
    bits & KIND_TAG_MASK == kind_pattern(k)
}

/// Whether word `bits` is one of the kinds `first..=last` (by discriminant):
/// one masked subtract-and-compare. Sound because `word_for_kind` is strictly
/// increasing in the kind id (page = base + k / 8, subkind = k % 8), so the
/// only masked words in the closed interval are those kinds' own.
// Cost: O(1).
#[inline(always)]
const fn word_kind_in(bits: u64, first: Kind, last: Kind) -> bool {
    (bits & KIND_TAG_MASK).wrapping_sub(kind_pattern(first))
        <= kind_pattern(last) - kind_pattern(first)
}

/// Whether word `bits` is an object `Instance`, `$`-itemized or not.
// Cost: O(1).
#[inline(always)]
pub(super) const fn word_is_instance(bits: u64) -> bool {
    word_kind_in(bits, Kind::Instance, Kind::InstanceItemized)
}
const _: () = assert!(Kind::InstanceItemized as u8 == Kind::Instance as u8 + 1);

// The ranges below rely on these kinds being declared contiguously.
const _: () = assert!(
    Kind::ContainerRefBoundDecont as u8 == Kind::ContainerRef as u8 + 3
        && Kind::ContainerRefBoundItemized as u8 == Kind::ContainerRef as u8 + 2
        && Kind::ContainerRefItemized as u8 == Kind::ContainerRef as u8 + 1
);
const _: () = assert!(Kind::ArrayLazy as u8 == Kind::ArrayList as u8 + 6);

/// The [`ValueView::Instance`] fields, without the rest of the enum.
pub struct InstancePeek<'a> {
    pub class_name: Symbol,
    pub attributes: GcRef<'a, InstanceAttrs>,
    pub id: u64,
}

/// What an element store finds in the slot it is about to write: see
/// [`crate::value::Value::element_store_shape`].
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ElementStoreShape {
    /// A plain value the store may overwrite.
    Plain,
    /// The element's own container (a cell, a `Scalar`, a `Proxy`, a
    /// variable reference): the store must go through it.
    Container,
    /// A `Pair`, which may be a binding marker; ask its view.
    Pair,
}

impl NanBox {
    /// [`ElementStoreShape`] of this word, from its kind tag alone: a few
    /// masked compares, no decode (#19294).
    // Cost: O(1).
    #[inline(always)]
    pub(in crate::value) fn element_store_shape(&self) -> ElementStoreShape {
        let bits = self.0.get();
        if word_kind_in(bits, Kind::ContainerRef, Kind::ContainerRefBoundDecont)
            || word_is_kind(bits, Kind::Scalar)
            || word_is_kind(bits, Kind::Proxy)
            || word_is_kind(bits, Kind::VarRef)
            || word_is_kind(bits, Kind::HashEntryRef)
        {
            ElementStoreShape::Container
        } else if word_is_kind(bits, Kind::Pair) || word_is_kind(bits, Kind::ValuePair) {
            ElementStoreShape::Pair
        } else {
            ElementStoreShape::Plain
        }
    }

    /// The shared cell of a `ContainerRef` word (any of its three flavours) —
    /// what `ValueView::ContainerRef` carries.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn as_container_ref(
        &self,
    ) -> Option<GcRef<'_, crate::value::ContainerCell>> {
        let bits = self.0.get();
        if word_kind_in(bits, Kind::ContainerRef, Kind::ContainerRefBoundDecont) {
            // SAFETY: the three ContainerRef kinds carry a Gc<ContainerCell>,
            // live for the &self borrow (the `view_kind` mapping).
            Some(unsafe { gc_guard(bits) })
        } else {
            None
        }
    }

    /// The shared cell of a `.VAR` `ContainerView` word — what
    /// `ValueView::ContainerView` carries.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn as_container_view(
        &self,
    ) -> Option<GcRef<'_, crate::value::ContainerCell>> {
        let bits = self.0.get();
        if word_is_kind(bits, Kind::ContainerView) {
            // SAFETY: ContainerView words carry a Gc<ContainerCell>, live for
            // the &self borrow (the `view_kind` mapping).
            Some(unsafe { gc_guard(bits) })
        } else {
            None
        }
    }

    /// The node and flavour of a word that views as `ValueView::Array`: the
    /// six `Array` kinds and the raw `VMArray` / `IterationBuffer` views, which
    /// present as a `List` (ADR-12666).
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn as_array(&self) -> Option<(GcRef<'_, ArrayData>, ArrayKind)> {
        let bits = self.0.get();
        let kind = match classify(bits) {
            Classified::Kind(Kind::ArrayList | Kind::VmArray | Kind::VmIterBuf) => ArrayKind::List,
            Classified::Kind(Kind::ArrayArray) => ArrayKind::Array,
            Classified::Kind(Kind::ArrayItemList) => ArrayKind::ItemList,
            Classified::Kind(Kind::ArrayItemArray) => ArrayKind::ItemArray,
            Classified::Kind(Kind::ArrayShaped) => ArrayKind::Shaped,
            Classified::Kind(Kind::ArrayItemShaped) => ArrayKind::ItemShaped,
            Classified::Kind(Kind::ArrayLazy) => ArrayKind::Lazy,
            _ => return None,
        };
        // SAFETY: every kind accepted above carries a Gc<ArrayData>, live for
        // the &self borrow (the `view_kind` mapping).
        let data: GcRef<'_, ArrayData> = unsafe { gc_guard(bits) };
        let kind = data.held_kind(kind);
        Some((data, kind))
    }

    /// The node of a word that views as `ValueView::Array`, borrowed — for a
    /// caller that only reads the elements.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn as_array_data(&self) -> Option<&ArrayData> {
        let bits = self.0.get();
        if word_kind_in(bits, Kind::ArrayList, Kind::ArrayLazy)
            || word_is_kind(bits, Kind::VmArray)
            || word_is_kind(bits, Kind::VmIterBuf)
        {
            // SAFETY: as in `as_array`.
            Some(unsafe { peek_gc::<ArrayData>(bits) })
        } else {
            None
        }
    }

    /// Whether this is an `Array`/`List` node (any of its kinds) or a plain,
    /// non-itemized `Hash` node: no raw VM collection, cell or wrapper. One
    /// masked range test and one compare.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn is_array_or_hash_node(&self) -> bool {
        let bits = self.0.get();
        word_kind_in(bits, Kind::ArrayList, Kind::ArrayLazy) || word_is_kind(bits, Kind::HashPlain)
    }

    /// Whether this is a plain object `Instance` that a `$` scalar store keeps
    /// exactly as it is: no declared slot can hold an Array/Hash subclass's
    /// backing store and nothing lives outside the slots, so
    /// `Interpreter::itemize_scalar_store_value` has no renderer mark to
    /// record and returns it unchanged (its Instance arm asks the same two
    /// facts first), and it is no Array, so it cannot be an identity re-store.
    /// A lazy `Match` answers `false` without being forced.
    // Cost: O(1): one tag test and a read of the attribute map's layout.
    #[inline]
    pub(in crate::value) fn is_inert_instance_store_payload(&self) -> bool {
        let bits = self.0.get();
        if !word_is_kind(bits, Kind::Instance) {
            return false;
        }
        // SAFETY: Instance words carry a Gc<InstanceAttrs>, live for the
        // &self borrow.
        let attrs = unsafe { peek_gc::<InstanceAttrs>(bits) };
        attrs.peek(|map| {
            !map.has_undeclared()
                && map.layout().is_some_and(|layout| {
                    !layout.declares_container_storage() && !layout.is_iterable()
                })
        })
    }

    /// Whether this is an object that iterates in list context: its class
    /// does `Iterable`, or it holds an Array/Hash subclass's backing store. A
    /// lazy `Match` answers `false` without being forced.
    // Cost: O(1): one tag test and, for an object, a read of the attribute
    // map's layout (two hash probes for one with undeclared attributes).
    #[inline]
    pub(in crate::value) fn is_iterable_instance(&self) -> bool {
        let bits = self.0.get();
        if !word_is_instance(bits) {
            return false;
        }
        // SAFETY: Instance words carry a Gc<InstanceAttrs>, live for the
        // &self borrow.
        let attrs = unsafe { peek_gc::<InstanceAttrs>(bits) };
        attrs.peek(|map| {
            map.layout().is_some_and(|layout| layout.is_iterable())
                || ((map.has_undeclared()
                    || map
                        .layout()
                        .is_none_or(|layout| layout.declares_container_storage()))
                    && (map.contains_key(crate::symbol::wk::array_storage())
                        || map.contains_key(crate::symbol::wk::hash_storage())))
        })
    }

    /// The fields of a word that views as `ValueView::Instance`: an
    /// `Instance`, or a lazy `Match`, which (exactly as `view()` does) is
    /// forced one level to present as one.
    // Cost: O(1); a lazy Match's first forcing is O(c), c = its captures.
    #[inline]
    pub(in crate::value) fn as_instance(&self) -> Option<InstancePeek<'_>> {
        let bits = self.0.get();
        if word_is_instance(bits) {
            // SAFETY: Instance words carry a Gc<InstanceAttrs>, live for the
            // &self borrow.
            let attrs = unsafe { peek_gc::<InstanceAttrs>(bits) };
            Some(InstancePeek {
                class_name: attrs.class_name(),
                id: attrs.id,
                attributes: unsafe { gc_guard(bits) },
            })
        } else if word_is_kind(bits, Kind::Match) {
            // The rare case: share `view_kind`'s forcing arm.
            match self.view() {
                ValueView::Instance {
                    class_name,
                    attributes,
                    id,
                } => Some(InstancePeek {
                    class_name,
                    attributes,
                    id,
                }),
                _ => None,
            }
        } else {
            None
        }
    }

    /// The class name of a plain `Instance` word (not a lazy `Match`, which
    /// this leaves unforced): a tag test and one field read.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn plain_instance_class(&self) -> Option<Symbol> {
        let bits = self.0.get();
        if word_is_instance(bits) {
            // SAFETY: Instance words carry a Gc<InstanceAttrs>.
            Some(unsafe { peek_gc::<InstanceAttrs>(bits) }.class_name())
        } else {
            None
        }
    }

    /// The built-in type of an `Int` (inline, boxed or big), `Num`, `Str`,
    /// `Bool`, `Rat`, `FatRat` (of any size) or `Complex` word, from the tag
    /// alone (a big rational's box says which of the two it is); `None` for
    /// anything else.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn builtin_scalar_type(&self) -> Option<Symbol> {
        use crate::symbol::wk;
        Some(match classify(self.0.get()) {
            Classified::Int(_) | Classified::Kind(Kind::IntBoxed | Kind::BigInt) => wk::int_type(),
            Classified::Num(_) => wk::num_type(),
            Classified::Kind(Kind::Str) => wk::str_type(),
            Classified::Kind(Kind::Bool) => wk::bool_type(),
            Classified::Kind(Kind::Rat) => wk::rat_type(),
            Classified::Kind(Kind::FatRat) => wk::fat_rat(),
            Classified::Kind(Kind::BigRat) if self.is_bigfatrat() => wk::fat_rat(),
            Classified::Kind(Kind::BigRat) => wk::rat_type(),
            Classified::Kind(Kind::Complex) => wk::complex_type(),
            _ => return None,
        })
    }

    /// Whether [`Self::builtin_scalar_type`] answers `Some`, without naming
    /// the type.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn is_builtin_scalar(&self) -> bool {
        matches!(
            classify(self.0.get()),
            Classified::Int(_)
                | Classified::Num(_)
                | Classified::Kind(
                    Kind::IntBoxed
                        | Kind::BigInt
                        | Kind::Str
                        | Kind::Bool
                        | Kind::Rat
                        | Kind::FatRat
                        | Kind::BigRat
                        | Kind::Complex
                )
        )
    }

    /// Whether this word is a big `Int` (`ValueView::BigInt`) — a pure tag
    /// probe.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn is_big_int(&self) -> bool {
        word_is_kind(self.0.get(), Kind::BigInt)
    }

    /// Whether this word is a `Promise` — a pure tag probe.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn is_promise(&self) -> bool {
        word_is_kind(self.0.get(), Kind::Promise)
    }

    /// The node of a word that views as `ValueView::Hash` (the
    /// [`Self::is_hash_view`] kinds) — what that variant carries.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn as_hash(&self) -> Option<GcRef<'_, crate::value::HashData>> {
        if self.is_hash_view() {
            // SAFETY: HashPlain, HashItemized and VmHash words carry a
            // Gc<HashData>, live for the &self borrow (the `view_kind` mapping).
            Some(unsafe { gc_guard(self.0.get()) })
        } else {
            None
        }
    }

    /// Whether this word views as `ValueView::Hash`: a plain or itemized
    /// `Hash`, or a raw `VMHash` (ADR-12666).
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn is_hash_view(&self) -> bool {
        let bits = self.0.get();
        word_kind_in(bits, Kind::HashPlain, Kind::HashItemized) || word_is_kind(bits, Kind::VmHash)
    }
}

const _: () = assert!(Kind::HashItemized as u8 == Kind::HashPlain as u8 + 1);
