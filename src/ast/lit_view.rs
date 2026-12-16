//! [`LitView`], the borrowed view of a [`Literal`](super::Literal).

use super::Literal;
use crate::value::{Value, ValueView};

/// What [`Literal::view`](super::Literal::view) answers: the kinds of constant source text spells.
/// Composite kinds say only what their readers ask (a pair's key, whether a
/// list is empty, whether a regex carries adverbs). A literal of any other
/// kind is [`LitView::Other`].
#[derive(Debug, Clone)]
pub(crate) enum LitView<'a> {
    Nil,
    Whatever,
    Bool(bool),
    Int(i64),
    BigInt(std::sync::Arc<num_bigint::BigInt>),
    Num(f64),
    Str(&'a str),
    Rat(i64, i64),
    /// A `FatRat`.
    FatRat,
    /// A `Rat` whose parts do not fit in 64 bits.
    BigRat,
    Complex(f64, f64),
    Package(crate::symbol::Symbol),
    /// A pair with a string key; [`Literal::pair_value`] gives its value.
    Pair(&'a str),
    /// A regex; `adverbs` when it was written with adverbs (`rx:i/.../`).
    Regex {
        adverbs: bool,
    },
    /// An array or list, and whether it is empty.
    Array {
        empty: bool,
    },
    /// A hash, and whether it is empty.
    Hash {
        empty: bool,
    },
    /// A slip (`Empty`), and whether it is empty.
    Slip {
        empty: bool,
    },
    /// A `<...>` word that reads as a number (`IntStr`, `RatStr`, ...), with
    /// its written text.
    Allomorph {
        text: &'a str,
    },
    Other,
}

impl<'a> LitView<'a> {
    #[inline]
    pub(super) fn of(value: &'a Value) -> Self {
        match value.view() {
            ValueView::Nil => LitView::Nil,
            ValueView::Whatever => LitView::Whatever,
            ValueView::Bool(b) => LitView::Bool(b),
            ValueView::Int(n) => LitView::Int(n),
            ValueView::BigInt(n) => LitView::BigInt(std::sync::Arc::clone(&n)),
            ValueView::Num(f) => LitView::Num(f),
            ValueView::Str(_) => value.as_str().map_or(LitView::Other, LitView::Str),
            ValueView::Rat(n, d) => LitView::Rat(n, d),
            ValueView::FatRat(..) => LitView::FatRat,
            ValueView::BigRat(..) => LitView::BigRat,
            ValueView::Complex(re, im) => LitView::Complex(re, im),
            ValueView::Package(name) => LitView::Package(name),
            ValueView::Pair(key, _) => LitView::Pair(key.as_str()),
            ValueView::Regex(_) => LitView::Regex { adverbs: false },
            ValueView::RegexWithAdverbs(_) => LitView::Regex { adverbs: true },
            ValueView::Array(items, _) => LitView::Array {
                empty: items.is_empty(),
            },
            ValueView::Hash(map) => LitView::Hash {
                empty: map.is_empty(),
            },
            ValueView::Slip(items) => LitView::Slip {
                empty: items.is_empty(),
            },
            ValueView::Mixin(inner, mixins)
                if crate::value::types::allomorph_type_name(inner, mixins).is_some() =>
            {
                mixins
                    .get("Str")
                    .and_then(Value::as_str)
                    .map_or(LitView::Other, |text| LitView::Allomorph { text })
            }
            _ => LitView::Other,
        }
    }
}

/// The value of a pair literal held as a runtime value.
#[inline]
pub(super) fn host_pair_value(value: &Value) -> Option<Literal> {
    match value.view() {
        ValueView::Pair(_, value) => Some(Literal::from(value.clone())),
        _ => None,
    }
}
