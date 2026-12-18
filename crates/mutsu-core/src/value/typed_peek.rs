//! `Value` wrappers over the NanBox typed peeks (`nanbox/peek_typed.rs`).
//!
//! Each one answers what one `if let ValueView::X(..) = v.view()` asks, with
//! the same payload, for the same kinds, in a tag test instead of a full
//! `view()` decode. Prefer them on hot paths that ask about one variant.

use super::*;

pub use super::nanbox::InstancePeek;

impl Value {
    /// The shared cell if this is a `ContainerRef` (any flavour): exactly
    /// `ValueView::ContainerRef`'s payload.
    // Cost: O(1).
    #[inline]
    pub fn as_container_ref(&self) -> Option<GcRef<'_, ContainerCell>> {
        self.0.as_container_ref()
    }

    /// The shared cell if this is a `.VAR` `ContainerView`: exactly
    /// `ValueView::ContainerView`'s payload.
    // Cost: O(1).
    #[inline]
    pub fn as_container_view(&self) -> Option<GcRef<'_, ContainerCell>> {
        self.0.as_container_view()
    }

    /// The node and flavour if this views as `ValueView::Array` (an `Array`
    /// kind, a raw `VMArray` or an `IterationBuffer` view).
    // Cost: O(1).
    #[inline]
    pub fn as_array(&self) -> Option<(GcRef<'_, ArrayData>, ArrayKind)> {
        self.0.as_array()
    }

    /// The node if this views as `ValueView::Hash` (a plain or itemized
    /// `Hash`, or a raw `VMHash`): exactly that variant's payload.
    // Cost: O(1).
    #[inline]
    pub fn as_hash(&self) -> Option<GcRef<'_, HashData>> {
        self.0.as_hash()
    }

    /// The key and value if this views as `ValueView::Pair` (a Pair whose
    /// key is a string): exactly that variant's payload.
    // Cost: O(1).
    #[inline]
    pub fn as_string_pair(&self) -> Option<(&String, &Value)> {
        self.0.as_string_pair()
    }

    /// The node, borrowed, if this views as `ValueView::Array`.
    // Cost: O(1).
    #[inline]
    pub fn as_array_data(&self) -> Option<&ArrayData> {
        self.0.as_array_data()
    }

    /// `ValueView::Instance`'s fields if this views as one (an `Instance`, or
    /// a lazy `Match`, forced one level exactly as `view()` forces it).
    // Cost: O(1); a lazy Match's first forcing is O(c), c = its captures.
    #[inline]
    pub fn as_instance(&self) -> Option<InstancePeek<'_>> {
        self.0.as_instance()
    }

    /// The class name if this is a plain `Instance` — `None` for a lazy
    /// `Match`, which stays unforced.
    // Cost: O(1).
    #[inline]
    pub fn plain_instance_class(&self) -> Option<Symbol> {
        self.0.plain_instance_class()
    }

    /// The built-in type of an `Int`, `Num`, `Str`, `Bool`, `Rat`, `FatRat` or
    /// `Complex` (the `ValueView` variants of those names), from the tag alone.
    // Cost: O(1).
    #[inline]
    pub fn builtin_scalar_type(&self) -> Option<Symbol> {
        self.0.builtin_scalar_type()
    }

    /// Whether this is an `Int`, `Num`, `Str`, `Bool`, `Rat`, `FatRat` or
    /// `Complex` — [`Self::builtin_scalar_type`] answering `Some` — from the
    /// tag alone.
    // Cost: O(1).
    #[inline]
    pub fn is_builtin_scalar(&self) -> bool {
        self.0.is_builtin_scalar()
    }

    /// The type object's symbol of a `Package` (`ValueView::Package`), from
    /// the tag alone.
    // Cost: O(1).
    #[inline]
    pub fn package_symbol(&self) -> Option<Symbol> {
        self.0.package_symbol()
    }

    /// Whether this views as `ValueView::BigInt` — a pure tag probe.
    // Cost: O(1).
    #[inline]
    pub fn is_big_int(&self) -> bool {
        self.0.is_big_int()
    }

    /// Whether this is a `Promise` — a pure tag probe.
    // Cost: O(1).
    #[inline]
    pub fn is_promise_value(&self) -> bool {
        self.0.is_promise()
    }

    /// Whether this views as `ValueView::Hash` (a `Hash`, itemized or not, or
    /// a raw `VMHash`), from the tag alone.
    // Cost: O(1).
    #[inline]
    pub fn is_hash_view(&self) -> bool {
        self.0.is_hash_view()
    }
}
