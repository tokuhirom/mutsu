//! The constant an [`Expr::Literal`](super::Expr::Literal) carries.
//!
//! ADR-21905 D2 makes the AST hold syntax-level literals instead of runtime
//! `Value`s, so the parser can move into a crate that does not depend on the
//! interpreter. The kinds source text spells most (`Nil`, `*`, booleans,
//! 64-bit integers, floats, strings, rationals, type names) are held natively
//! (slice 3b-2b, step 6). Every other kind (big numbers, complex numbers,
//! pairs, regexes, allomorphs, containers, versions) is still a runtime value
//! in a [`HostValue`] slot, which ADR-21905 slice 4 turns into an opaque
//! host slot. Readers see both through [`LitView`]; the compiler and other
//! host-side consumers take [`Literal::to_value`].

use super::HostValue;
use crate::symbol::Symbol;
use crate::value::{Value, ValueView, make_big_rat, make_rat};
use std::sync::Arc;

/// A constant in the AST. See the module documentation.
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub(crate) struct Literal(Repr);

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
enum Repr {
    Nil,
    Whatever,
    Bool(bool),
    Int(i64),
    Num(f64),
    Str(Arc<str>),
    /// A normalized `Rat` (`make_rat`'s output, `NaN`/`Inf` included).
    Rat(i64, i64),
    Package(Symbol),
    Host(HostValue),
}

impl std::hash::Hash for Literal {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        std::mem::discriminant(&self.0).hash(state);
        match &self.0 {
            Repr::Nil | Repr::Whatever => {}
            Repr::Bool(b) => b.hash(state),
            Repr::Int(n) => n.hash(state),
            Repr::Num(f) => f.to_bits().hash(state),
            Repr::Str(s) => s.hash(state),
            Repr::Rat(n, d) => (n, d).hash(state),
            Repr::Package(name) => name.hash(state),
            Repr::Host(value) => value.hash(state),
        }
    }
}

impl Literal {
    /// `Nil`.
    pub(crate) const NIL: Literal = Literal(Repr::Nil);
    /// `True`.
    pub(crate) const TRUE: Literal = Literal(Repr::Bool(true));
    /// `False`.
    pub(crate) const FALSE: Literal = Literal(Repr::Bool(false));
    /// `*`.
    pub(crate) const WHATEVER: Literal = Literal(Repr::Whatever);

    /// A string literal.
    #[inline]
    pub(crate) fn str(s: String) -> Self {
        Literal(Repr::Str(Arc::from(s)))
    }

    /// A string literal from a borrowed string.
    #[inline]
    pub(crate) fn str_from(s: &str) -> Self {
        Literal(Repr::Str(Arc::from(s)))
    }

    /// An integer literal that fits in 64 bits.
    #[inline]
    pub(crate) fn int(n: i64) -> Self {
        Literal(Repr::Int(n))
    }

    /// An integer literal of any size.
    #[inline]
    pub(crate) fn bigint(n: num_bigint::BigInt) -> Self {
        Literal::from(Value::bigint(n))
    }

    /// A floating-point literal.
    #[inline]
    pub(crate) fn num(f: f64) -> Self {
        Literal(Repr::Num(f))
    }

    /// `True` or `False`.
    #[inline]
    pub(crate) fn truth(b: bool) -> Self {
        Literal(Repr::Bool(b))
    }

    /// A type-object literal naming a package.
    #[inline]
    pub(crate) fn package(sym: crate::symbol::Symbol) -> Self {
        Literal(Repr::Package(sym))
    }

    /// A rational literal (`1/3`, `0.5`).
    #[inline]
    pub(crate) fn rat(num: i64, den: i64) -> Self {
        Literal::from(make_rat(num, den))
    }

    /// A rational literal whose parts do not fit in 64 bits.
    #[inline]
    pub(crate) fn big_rat(num: num_bigint::BigInt, den: num_bigint::BigInt) -> Self {
        Literal::from(make_big_rat(num, den))
    }

    /// A complex literal (`3i`, `1+2i`).
    #[inline]
    pub(crate) fn complex(re: f64, im: f64) -> Self {
        Literal::from(Value::complex(re, im))
    }

    /// A version literal (`v1.2.3`).
    #[inline]
    pub(crate) fn version(text: &str) -> Self {
        Literal::from(Value::version_from_str(text))
    }

    /// A regex literal with no adverbs, from its pattern text.
    #[inline]
    pub(crate) fn regex(pattern: String) -> Self {
        Literal::from(Value::regex(pattern))
    }

    /// An integer literal of any size, kept in 64 bits when it fits.
    #[inline]
    pub(crate) fn integer(n: num_bigint::BigInt) -> Self {
        Literal::from(Value::from_bigint(n))
    }

    /// A pair literal with a string key (`delete => True`).
    #[inline]
    pub(crate) fn pair(key: String, value: Literal) -> Self {
        Literal::from(Value::pair(key, value.to_value()))
    }

    /// `∅`, the empty `Set`.
    #[inline]
    pub(crate) fn empty_set() -> Self {
        Literal::from(Value::set(std::collections::HashSet::new()))
    }

    /// An empty `@`-sigil default (`[]`).
    #[inline]
    pub(crate) fn empty_array() -> Self {
        Literal::from(Value::real_array(Vec::new()))
    }

    /// A borrowed view of the literal, for matching on its kind. It names
    /// only what source text can spell, so a reader that matches it does not
    /// depend on the runtime's `Value` (ADR-21905 D2, slice 3b-2b step 4).
    #[inline]
    pub(crate) fn view(&self) -> LitView<'_> {
        match &self.0 {
            Repr::Nil => LitView::Nil,
            Repr::Whatever => LitView::Whatever,
            Repr::Bool(b) => LitView::Bool(*b),
            Repr::Int(n) => LitView::Int(*n),
            Repr::Num(f) => LitView::Num(*f),
            Repr::Str(s) => LitView::Str(s),
            Repr::Rat(n, d) => LitView::Rat(*n, *d),
            Repr::Package(name) => LitView::Package(*name),
            Repr::Host(value) => LitView::of(value.value()),
        }
    }

    /// The runtime value of a literal held in a host slot.
    #[inline]
    fn host(&self) -> Option<&Value> {
        match &self.0 {
            Repr::Host(value) => Some(value.value()),
            _ => None,
        }
    }

    /// The runtime value this literal stands for, owned: what a host-side
    /// consumer (an import list, a slang host, the compiler) is handed.
    #[inline]
    pub(crate) fn to_value(&self) -> Value {
        match &self.0 {
            Repr::Nil => Value::NIL,
            Repr::Whatever => Value::WHATEVER,
            Repr::Bool(b) => Value::truth(*b),
            Repr::Int(n) => Value::int(*n),
            Repr::Num(f) => Value::num(*f),
            Repr::Str(s) => Value::str_from(s),
            Repr::Rat(n, d) => make_rat(*n, *d),
            Repr::Package(name) => Value::package(*name),
            Repr::Host(value) => value.value().clone(),
        }
    }

    /// The literal's truthiness (`so`).
    #[inline]
    pub(crate) fn truthy(&self) -> bool {
        match &self.0 {
            Repr::Nil => false,
            Repr::Bool(b) => *b,
            Repr::Int(n) => *n != 0,
            Repr::Host(value) => value.value().truthy(),
            _ => self.to_value().truthy(),
        }
    }

    /// The literal's type name (`Int`, `Str`, `Rat`, ...).
    #[inline]
    pub(crate) fn type_name(&self) -> String {
        crate::value::what_type_name(&self.to_value())
    }

    /// The source text of an anonymous `regex`/`token`/`rule` declarator's
    /// literal, if this is one.
    #[inline]
    pub(crate) fn regex_declared_source(&self) -> Option<&str> {
        self.host()?.regex_declared_source()
    }

    /// The value of a pair literal.
    #[inline]
    pub(crate) fn pair_value(&self) -> Option<Literal> {
        match self.host()?.view() {
            ValueView::Pair(_, value) => Some(Literal::from(value.clone())),
            _ => None,
        }
    }

    /// The literal's text, if it is a string.
    #[inline]
    pub(crate) fn as_str(&self) -> Option<&str> {
        match &self.0 {
            Repr::Str(s) => Some(s),
            Repr::Host(value) => value.value().as_str(),
            _ => None,
        }
    }

    /// The literal's integer, if it is one that fits in 64 bits.
    #[inline]
    pub(crate) fn as_int(&self) -> Option<i64> {
        match &self.0 {
            Repr::Int(n) => Some(*n),
            Repr::Host(value) => value.value().as_int(),
            _ => None,
        }
    }

    /// Whether the literal is `Nil`.
    #[inline]
    pub(crate) fn is_nil(&self) -> bool {
        matches!(self.0, Repr::Nil)
    }

    /// The literal's string form (`Str` coercion).
    #[inline]
    pub(crate) fn to_string_value(&self) -> String {
        match &self.0 {
            Repr::Str(s) => s.to_string(),
            Repr::Int(n) => n.to_string(),
            _ => self.to_value().to_string_value(),
        }
    }

    /// Consumes the literal, returning its runtime value.
    #[inline]
    pub(crate) fn into_value(self) -> Value {
        match self.0 {
            Repr::Host(value) => value.into_value(),
            _ => self.to_value(),
        }
    }
}

impl From<Value> for Literal {
    #[inline]
    fn from(value: Value) -> Self {
        Literal(match value.view() {
            ValueView::Nil => Repr::Nil,
            ValueView::Whatever => Repr::Whatever,
            ValueView::Bool(b) => Repr::Bool(b),
            ValueView::Int(n) => Repr::Int(n),
            ValueView::Num(f) => Repr::Num(f),
            ValueView::Str(_) if let Some(s) = value.as_str() => Repr::Str(Arc::from(s)),
            ValueView::Rat(n, d) => Repr::Rat(n, d),
            ValueView::Package(name) => Repr::Package(name),
            _ => Repr::Host(HostValue::new(value)),
        })
    }
}

impl From<Literal> for Value {
    #[inline]
    fn from(literal: Literal) -> Self {
        literal.into_value()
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
