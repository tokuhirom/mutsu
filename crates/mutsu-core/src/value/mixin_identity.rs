//! Which coercion methods are the identity on a value of a core type.
//!
//! Rakudo's core types answer a coercion to a type they already are with
//! `self` (`method Int(Int:D:) { self }`, `Str.Str`, `Num.Numeric`, ...), so a
//! value with a role mixed in (`5 but R`) keeps the role through it. Other
//! coercions build a new value and drop the mixin.

use super::{Value, ValueView};

/// The methods without arguments, besides the coercions, that an `Int` answers
/// with itself.
const INTEGERS_SELF: [&str; 6] = ["floor", "ceiling", "truncate", "round", "narrow", "conj"];

/// Whether `.<method>()` on `value` returns `value` itself in rakudo.
// Cost: O(1).
pub fn is_identity_coercion(value: &Value, method: &str) -> bool {
    match value.view() {
        ValueView::Bool(_) => method == "Bool" || INTEGERS_SELF.contains(&method),
        ValueView::Int(_) | ValueView::BigInt(_) => {
            matches!(method, "Int" | "Numeric" | "Real") || INTEGERS_SELF.contains(&method)
        }
        ValueView::Num(_) => matches!(method, "Num" | "Numeric" | "Real" | "conj"),
        ValueView::Rat(..) | ValueView::BigRat(..) => {
            matches!(method, "Rat" | "Numeric" | "Real" | "conj")
        }
        ValueView::Complex(..) => matches!(method, "Complex" | "Numeric"),
        ValueView::Str(_) => method == "Str",
        _ => false,
    }
}

/// Whether the prefix coercion that calls `method` (`+` → `Numeric`, `~` →
/// `Str`, `?` → `Bool`) returns the `but`-mixed `value` itself: the wrapped
/// value already is that type, the mixin overrides nothing for it, and the
/// value is not an allomorph (`+<42>` is the plain `Int`).
// Cost: O(1).
pub fn prefix_coercion_keeps_mixin(value: &Value, method: &str) -> bool {
    // Tag-probed first: `~$/` runs once per capture in grammar actions, and a
    // `view()` would materialize every lazy Match.
    if !value.is_mixin_value() {
        return false;
    }
    let ValueView::Mixin(inner, mixins) = value.view() else {
        return false;
    };
    !mixins.contains_key(method) && keeps_mixin_through(inner, mixins, method)
}

/// Whether `.<method>()` on the value `inner` with `mixins` mixed into it
/// returns the mixed value itself: a `but` mixin (a role, or `but <value>`)
/// over a value that already is the coercion's type. An allomorph's coercion
/// builds its plain number, and a Match (a Str carrying its match state as a
/// mixin) stringifies to a plain Str.
// Cost: O(k), k = mixin keys scanned for the role marker.
pub fn keeps_mixin_through(inner: &Value, mixins: &super::MixinOverrides, method: &str) -> bool {
    let is_but = mixins.contains_key(super::types::VALUE_MIXIN_MARKER)
        || mixins.keys().any(|k| k.starts_with("__mutsu_role__"));
    is_but
        && super::types::allomorph_type_name(inner, mixins).is_none()
        && is_identity_coercion(inner, method)
}

/// Whether `.<method>()` on the `Rat` `inner` makes its answer with
/// `self.new`, so that the answer is of the type of the mixed value too
/// (`(2.5 but R).succ` is a `Rat+{R}`).
// Cost: O(k), k = mixin keys scanned for the role marker.
pub fn makes_mixin_like(inner: &Value, mixins: &super::MixinOverrides, method: &str) -> bool {
    matches!(method, "abs" | "succ" | "pred" | "norm" | "narrow")
        && matches!(inner.view(), ValueView::Rat(..) | ValueView::BigRat(..))
        && keeps_mixin_through(inner, mixins, "Rat")
}
