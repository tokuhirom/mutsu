//! The constant an [`Expr::Literal`](super::Expr::Literal) carries.
//!
//! ADR-21905 D2 makes the AST hold syntax-level literals instead of runtime
//! `Value`s, so the parser can move into a crate that does not depend on the
//! interpreter. This is the first step of that migration (slice 3a): a newtype
//! that still wraps a `Value` and dereferences to it, so every reader keeps
//! working while the constructors are funnelled through one type. Later steps
//! change its representation to a value-free enum and move the readers off
//! `Deref`.

use crate::value::{Value, ValueView, make_big_rat, make_rat};

/// A constant in the AST. See the module documentation.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
#[serde(transparent)]
pub(crate) struct Literal(Value);

impl Literal {
    /// `Nil`.
    pub(crate) const NIL: Literal = Literal(Value::NIL);
    /// `True`.
    pub(crate) const TRUE: Literal = Literal(Value::TRUE);
    /// `False`.
    pub(crate) const FALSE: Literal = Literal(Value::FALSE);
    /// `*`.
    pub(crate) const WHATEVER: Literal = Literal(Value::WHATEVER);

    /// A string literal.
    #[inline]
    pub(crate) fn str(s: String) -> Self {
        Literal(Value::str(s))
    }

    /// A string literal from a borrowed string.
    #[inline]
    pub(crate) fn str_from(s: &str) -> Self {
        Literal(Value::str_from(s))
    }

    /// An integer literal that fits in 64 bits.
    #[inline]
    pub(crate) fn int(n: i64) -> Self {
        Literal(Value::int(n))
    }

    /// An integer literal of any size.
    #[inline]
    pub(crate) fn bigint(n: num_bigint::BigInt) -> Self {
        Literal(Value::bigint(n))
    }

    /// A floating-point literal.
    #[inline]
    pub(crate) fn num(f: f64) -> Self {
        Literal(Value::num(f))
    }

    /// `True` or `False`.
    #[inline]
    pub(crate) fn truth(b: bool) -> Self {
        Literal(Value::truth(b))
    }

    /// A type-object literal naming a package.
    #[inline]
    pub(crate) fn package(sym: crate::symbol::Symbol) -> Self {
        Literal(Value::package(sym))
    }

    /// A rational literal (`1/3`, `0.5`).
    #[inline]
    pub(crate) fn rat(num: i64, den: i64) -> Self {
        Literal(make_rat(num, den))
    }

    /// A rational literal whose parts do not fit in 64 bits.
    #[inline]
    pub(crate) fn big_rat(num: num_bigint::BigInt, den: num_bigint::BigInt) -> Self {
        Literal(make_big_rat(num, den))
    }

    /// A complex literal (`3i`, `1+2i`).
    #[inline]
    pub(crate) fn complex(re: f64, im: f64) -> Self {
        Literal(Value::complex(re, im))
    }

    /// A version literal (`v1.2.3`).
    #[inline]
    pub(crate) fn version(text: &str) -> Self {
        Literal(Value::version_from_str(text))
    }

    /// A regex literal with no adverbs, from its pattern text.
    #[inline]
    pub(crate) fn regex(pattern: String) -> Self {
        Literal(Value::regex(pattern))
    }

    /// An integer literal of any size, kept in 64 bits when it fits.
    #[inline]
    pub(crate) fn integer(n: num_bigint::BigInt) -> Self {
        Literal(Value::from_bigint(n))
    }

    /// A pair literal with a string key (`delete => True`).
    #[inline]
    pub(crate) fn pair(key: String, value: Literal) -> Self {
        Literal(Value::pair(key, value.0))
    }

    /// `∅`, the empty `Set`.
    #[inline]
    pub(crate) fn empty_set() -> Self {
        Literal(Value::set(std::collections::HashSet::new()))
    }

    /// An empty `@`-sigil default (`[]`).
    #[inline]
    pub(crate) fn empty_array() -> Self {
        Literal(Value::real_array(Vec::new()))
    }

    /// The runtime value this literal stands for.
    #[inline]
    pub(crate) fn value(&self) -> &Value {
        &self.0
    }

    /// The runtime value this literal stands for, mutably.
    #[inline]
    pub(crate) fn value_mut(&mut self) -> &mut Value {
        &mut self.0
    }

    /// A borrowed view of the literal, for matching on its kind. It names
    /// only what source text can spell, so a reader that matches it does not
    /// depend on the runtime's `Value` (ADR-21905 D2, slice 3b-2b step 4).
    #[inline]
    pub(crate) fn view(&self) -> LitView<'_> {
        LitView::of(&self.0)
    }

    /// The runtime value this literal stands for, owned: what a host-side
    /// consumer (an import list, a slang host, the compiler) is handed.
    #[inline]
    pub(crate) fn to_value(&self) -> Value {
        self.0.clone()
    }

    /// The literal's truthiness (`so`).
    #[inline]
    pub(crate) fn truthy(&self) -> bool {
        self.0.truthy()
    }

    /// The literal's type name (`Int`, `Str`, `Rat`, ...).
    #[inline]
    pub(crate) fn type_name(&self) -> String {
        crate::value::what_type_name(&self.0)
    }

    /// The source text of an anonymous `regex`/`token`/`rule` declarator's
    /// literal, if this is one.
    #[inline]
    pub(crate) fn regex_declared_source(&self) -> Option<&str> {
        self.0.regex_declared_source()
    }

    /// The value of a pair literal.
    #[inline]
    pub(crate) fn pair_value(&self) -> Option<Literal> {
        match self.0.view() {
            ValueView::Pair(_, value) => Some(Literal(value.clone())),
            _ => None,
        }
    }

    /// The literal's text, if it is a string.
    #[inline]
    pub(crate) fn as_str(&self) -> Option<&str> {
        self.0.as_str()
    }

    /// The literal's integer, if it is one that fits in 64 bits.
    #[inline]
    pub(crate) fn as_int(&self) -> Option<i64> {
        self.0.as_int()
    }

    /// Whether the literal is `Nil`.
    #[inline]
    pub(crate) fn is_nil(&self) -> bool {
        self.0.is_nil()
    }

    /// The literal's string form (`Str` coercion).
    #[inline]
    pub(crate) fn to_string_value(&self) -> String {
        self.0.to_string_value()
    }

    /// Consumes the literal, returning its runtime value.
    #[inline]
    pub(crate) fn into_value(self) -> Value {
        self.0
    }
}

impl From<Value> for Literal {
    #[inline]
    fn from(value: Value) -> Self {
        Literal(value)
    }
}

impl From<Literal> for Value {
    #[inline]
    fn from(literal: Literal) -> Self {
        literal.0
    }
}

/// What [`Literal::view`] answers: the kinds of constant source text spells.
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
    /// A `FatRat` (its parts are read through [`Literal::value`] for now).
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
    fn of(value: &'a Value) -> Self {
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
