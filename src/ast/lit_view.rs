//! [`LitView`], the borrowed view of a [`Literal`](super::Literal).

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
