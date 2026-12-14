//! The capture a user `trait_mod:<is>` handler arms while it runs
//! (ADR-21711 E4, part of the `types` subsystem).

use crate::value::Value;

/// What a `does`/`but` performed inside a user trait handler mixed in, kept
/// for the code that applies the trait once the handler returns.
///
/// The handler is user code, so no call path connects the `does` to that
/// reader: arming [`key`](Self::key) opens the capture, and every `does`/`but`
/// that runs while it is armed records its result. Each arming site saves and
/// restores the members it uses around the handler, so a nested trait
/// application does not clobber the outer one.
#[derive(Default)]
pub(crate) struct TraitWritebackCapture {
    /// When set, `does` on a routine parameter inside `trait_mod:<is>` stores
    /// the resulting Mixin value for writeback to the outer scope. Holds the
    /// name of the variable or routine the trait is applied to.
    pub(crate) key: Option<String>,
    /// The captured Mixin value: whichever `does`/`but` ran LAST while
    /// [`key`](Self::key) was armed, regardless of its target.
    /// `apply_attribute_traits` reads this to detect and invoke a role's
    /// `compose` hook (AttrX::Lazy's shape mixes a role into `$class.HOW`
    /// specifically so this fires).
    pub(crate) value: Option<Value>,
    /// Like [`value`](Self::value), but captured ONLY when the `does` target
    /// is (or wraps) an Attribute instance, i.e. NOT a `$class.HOW` mixin,
    /// which persists through its own dedicated path (`eval_does_values`'s
    /// `how_target_from_value` branch writes `registry.class_how_values`). A
    /// handler that mixes into both `$attr` AND `$class.HOW` (AttrX::Lazy:
    /// `$attr does LazyAttribute; ... $class.HOW does
    /// LazyAttributeContainerHOW`) needs both captured separately: `value`
    /// for whichever ran last (to find the compose hook), this one for the
    /// attribute's OWN resulting value, cached as its `^attributes`
    /// meta-object. Conflating the two lost the attribute's own mixin
    /// whenever a HOW-mixin ran last, corrupting the cache a later
    /// re-registration of the class reuses (#8806).
    pub(crate) attr_value: Option<Value>,
}
