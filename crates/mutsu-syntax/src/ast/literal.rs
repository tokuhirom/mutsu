//! The constant an [`Expr::Literal`](super::Expr::Literal) carries.
//!
//! ADR-21905 D2 makes the AST hold syntax-level literals instead of runtime
//! `Value`s, so the parser can move into a crate that does not depend on the
//! interpreter. Every kind source text spells is held natively: `Nil`, `*`,
//! booleans, integers of any size, floats, strings, rationals, complex
//! numbers, versions, type names, string-keyed pairs, `∅`, `[]` and the
//! allomorphs of `<...>` words (slice 3b-2b step 6 and slice 3c). Only the
//! constants the host builds (a regex, a `Signature`, a value a BEGIN block
//! computed) are still a runtime value in a [`HostValue`] slot. Readers see
//! both through [`LitView`]; the compiler and other host-side consumers take
//! `Literal::to_value` (`value/literal_value.rs`).

use super::HostValue;
pub use super::lit_view::LitView;
use crate::symbol::Symbol;
use num_bigint::BigInt;
use num_traits::{Signed, ToPrimitive, Zero};
use std::sync::Arc;

/// A constant in the AST. See the module documentation.
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct Literal(pub Repr);

/// What a [`Literal`] holds. Only `ast` and the host's conversion
/// (`value/literal_value.rs`) look inside.
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub enum Repr {
    Nil,
    Whatever,
    Bool(bool),
    Int(i64),
    /// An integer kept big even when it would fit in 64 bits (`Literal::bigint`).
    BigInt(Arc<BigInt>),
    Num(f64),
    Str(Arc<str>),
    /// A normalized `Rat` (`NaN`/`Inf` included).
    Rat(i64, i64),
    /// A normalized `Rat` whose parts do not fit in 64 bits.
    BigRat(Arc<BigInt>, Arc<BigInt>),
    Complex(f64, f64),
    /// A version literal, as written after the `v`.
    Version(Arc<str>),
    Package(Symbol),
    /// A pair with a string key.
    Pair(Arc<str>, Box<Literal>),
    /// A `Uni` subtype (`NFC`, `NFD`, ...) and its normalized text.
    Uni(Arc<str>, Arc<str>),
    /// `∅`.
    EmptySet,
    /// An empty `@`-sigil default (`[]`).
    EmptyArray,
    /// `Empty`, the empty `Slip`.
    EmptySlip,
    /// A `<...>` word that reads as a number: its text and its number.
    Allomorph(Arc<str>, Box<Literal>),
    /// A regex literal; the host builds its code object.
    Regex(super::regex_lit::RegexLit),
    Host(HostValue),
}

impl std::hash::Hash for Literal {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        std::mem::discriminant(&self.0).hash(state);
        match &self.0 {
            Repr::Nil | Repr::Whatever | Repr::EmptySet | Repr::EmptyArray | Repr::EmptySlip => {}
            Repr::Bool(b) => b.hash(state),
            Repr::Int(n) => n.hash(state),
            Repr::BigInt(n) => n.hash(state),
            Repr::Num(f) => f.to_bits().hash(state),
            Repr::Str(s) | Repr::Version(s) => s.hash(state),
            Repr::Rat(n, d) => (n, d).hash(state),
            Repr::BigRat(n, d) => (n, d).hash(state),
            Repr::Complex(re, im) => (re.to_bits(), im.to_bits()).hash(state),
            Repr::Package(name) => name.hash(state),
            Repr::Uni(form, text) => (form, text).hash(state),
            Repr::Pair(key, value) | Repr::Allomorph(key, value) => {
                key.hash(state);
                value.hash(state);
            }
            Repr::Regex(lit) => lit.hash(state),
            Repr::Host(value) => value.hash(state),
        }
    }
}

/// `num/den` in lowest terms with a positive denominator; a zero denominator
/// gives `NaN` (`0/0`), `Inf` (`1/0`) or `-Inf` (`-1/0`). `make_rat` builds
/// its `Rat` from this.
// Cost: O(log min(num, den)) (Euclid).
#[inline]
pub fn normalize_rat(num: i64, den: i64) -> (i64, i64) {
    if den == 0 {
        return (num.signum(), 0);
    }
    let (mut a, mut b) = (num.wrapping_abs(), den.wrapping_abs());
    while b != 0 {
        (a, b) = (b, a % b);
    }
    let (n, d) = (num / a, den / a);
    if d < 0 { (-n, -d) } else { (n, d) }
}

/// The host's answers about a literal whose `Str`, truthiness or type the
/// syntax side cannot work out alone (a `Num`, a `Rat`, a host object).
pub struct LiteralHost {
    /// The literal's `Str`.
    pub to_string: fn(&Literal) -> String,
    /// The literal's truthiness (`so`).
    pub truthy: fn(&Literal) -> bool,
    /// The literal's type name (`Int`, `Str`, `Rat`, ...).
    pub type_name: fn(&Literal) -> String,
    /// The literal's value as a `Num` (`.Num`).
    pub to_num: fn(&Literal) -> f64,
}

static LITERAL_HOST: std::sync::OnceLock<&'static LiteralHost> = std::sync::OnceLock::new();

/// Install the host's answers. The first install wins.
// Cost: O(1).
pub fn install_literal_host(host: &'static LiteralHost) {
    let _ = LITERAL_HOST.set(host);
}

impl Literal {
    /// The literal's string form (`Str` coercion).
    // Cost: O(n), n = length of the text; the host's work for other kinds.
    pub fn to_string_value(&self) -> String {
        match &self.0 {
            Repr::Str(s) => s.to_string(),
            Repr::Int(n) => n.to_string(),
            Repr::Bool(b) => if *b { "True" } else { "False" }.to_string(),
            Repr::Host(host) if let Some(s) = host.object().as_str() => s.to_string(),
            _ => match LITERAL_HOST.get() {
                Some(host) => (host.to_string)(self),
                None => format!("{self:?}"),
            },
        }
    }

    /// The literal's truthiness (`so`).
    // Cost: O(1) for the common kinds; the host's work otherwise.
    pub fn truthy(&self) -> bool {
        match &self.0 {
            Repr::Nil => false,
            Repr::Bool(b) => *b,
            Repr::Int(n) => *n != 0,
            Repr::Host(host) => host.object().truthy(),
            _ => match LITERAL_HOST.get() {
                Some(host) => (host.truthy)(self),
                None => true,
            },
        }
    }

    /// The literal's type name (`Int`, `Str`, `Rat`, ...).
    // Cost: the host's answer.
    pub fn type_name(&self) -> String {
        match LITERAL_HOST.get() {
            Some(host) => (host.type_name)(self),
            None => match &self.0 {
                Repr::Int(_) | Repr::BigInt(_) => "Int",
                Repr::Str(_) => "Str",
                Repr::Num(_) => "Num",
                Repr::Bool(_) => "Bool",
                Repr::Rat(..) | Repr::BigRat(..) => "Rat",
                _ => "Any",
            }
            .to_string(),
        }
    }

    /// The literal's `.Num`: an integer or a float here, any other value
    /// through the host (`None` with no host).
    // Cost: O(1) for an `Int` or `Num`; the host's conversion otherwise.
    pub fn to_num(&self) -> Option<f64> {
        match &self.0 {
            Repr::Int(n) => Some(*n as f64),
            Repr::Num(f) => Some(*f),
            _ => LITERAL_HOST.get().map(|host| (host.to_num)(self)),
        }
    }
}

impl super::Expr {
    /// The `expr` of a declaration of `name` (with its sigil unless `$`) that
    /// has no initializer.
    // Cost: O(1).
    pub fn uninitialized(name: &str) -> Self {
        match name.as_bytes().first() {
            Some(b'@') => Self::Literal(Literal::empty_array()),
            Some(b'%') => Self::Hash(Vec::new(), super::HashSpelling::Composer),
            _ => Self::Literal(Literal::NIL),
        }
    }
}

impl Literal {
    /// `Nil`.
    pub const NIL: Literal = Literal(Repr::Nil);
    /// `True`.
    pub const TRUE: Literal = Literal(Repr::Bool(true));
    /// `False`.
    pub const FALSE: Literal = Literal(Repr::Bool(false));
    /// `*`.
    pub const WHATEVER: Literal = Literal(Repr::Whatever);

    /// A string literal.
    #[inline]
    pub fn str(s: String) -> Self {
        Literal(Repr::Str(Arc::from(s)))
    }

    /// A string literal from a borrowed string.
    #[inline]
    pub fn str_from(s: &str) -> Self {
        Literal(Repr::Str(Arc::from(s)))
    }

    /// An integer literal that fits in 64 bits.
    #[inline]
    pub fn int(n: i64) -> Self {
        Literal(Repr::Int(n))
    }

    /// An integer literal of any size, kept big.
    #[inline]
    pub fn bigint(n: BigInt) -> Self {
        Literal(Repr::BigInt(Arc::new(n)))
    }

    /// An integer literal of any size, kept in 64 bits when it fits.
    #[inline]
    pub fn integer(n: BigInt) -> Self {
        match n.to_i64() {
            Some(i) => Literal(Repr::Int(i)),
            None => Literal::bigint(n),
        }
    }

    /// A floating-point literal.
    #[inline]
    pub fn num(f: f64) -> Self {
        Literal(Repr::Num(f))
    }

    /// `True` or `False`.
    #[inline]
    pub fn truth(b: bool) -> Self {
        Literal(Repr::Bool(b))
    }

    /// A type-object literal naming a package.
    #[inline]
    pub fn package(sym: Symbol) -> Self {
        Literal(Repr::Package(sym))
    }

    /// A rational literal (`1/3`, `0.5`).
    #[inline]
    pub fn rat(num: i64, den: i64) -> Self {
        let (n, d) = normalize_rat(num, den);
        Literal(Repr::Rat(n, d))
    }

    /// A rational literal whose parts may not fit in 64 bits.
    pub fn big_rat(num: BigInt, den: BigInt) -> Self {
        if den.is_zero() {
            let sign = if num.is_zero() {
                0
            } else if num.is_positive() {
                1
            } else {
                -1
            };
            return Literal(Repr::Rat(sign, 0));
        }
        let g = num_integer::Integer::gcd(&num, &den);
        let (mut n, mut d) = (num / &g, den / &g);
        if d.is_negative() {
            n = -n;
            d = -d;
        }
        Self::reduced_rat(n, d)
    }

    /// `n / d`, already in lowest terms with `d` above zero.
    // Cost: O(1).
    pub(crate) fn reduced_rat(n: BigInt, d: BigInt) -> Self {
        match (n.to_i64(), d.to_i64()) {
            (Some(n), Some(d)) => Literal(Repr::Rat(n, d)),
            _ => Literal(Repr::BigRat(Arc::new(n), Arc::new(d))),
        }
    }

    /// A complex literal (`3i`, `1+2i`).
    #[inline]
    pub fn complex(re: f64, im: f64) -> Self {
        Literal(Repr::Complex(re, im))
    }

    /// A version literal (`v1.2.3`), from the text after the `v`.
    #[inline]
    pub fn version(text: &str) -> Self {
        Literal(Repr::Version(Arc::from(text)))
    }

    /// Whether this is a version literal (`v1.2`).
    // Cost: O(1).
    pub fn is_version(&self) -> bool {
        matches!(self.0, Repr::Version(_))
    }

    /// A pair literal with a string key (`delete => True`).
    #[inline]
    pub fn pair(key: String, value: Literal) -> Self {
        Literal(Repr::Pair(Arc::from(key), Box::new(value)))
    }

    /// A `Uni` string normalized to `form` (`NFC`, `NFD`, `NFKC`, `NFKD`).
    #[inline]
    pub fn uni(form: &str, text: &str) -> Self {
        Literal(Repr::Uni(Arc::from(form), Arc::from(text)))
    }

    /// `∅`, the empty `Set`.
    #[inline]
    pub fn empty_set() -> Self {
        Literal(Repr::EmptySet)
    }

    /// An empty `@`-sigil default (`[]`).
    #[inline]
    pub fn empty_array() -> Self {
        Literal(Repr::EmptyArray)
    }

    /// `Empty`, the empty `Slip`.
    #[inline]
    pub fn empty_slip() -> Self {
        Literal(Repr::EmptySlip)
    }

    /// The allomorph of a `<...>` word that reads as `number` (`IntStr`,
    /// `RatStr`, `NumStr`, `ComplexStr`), keeping the word's `text`.
    #[inline]
    pub fn allomorph(text: &str, number: Literal) -> Self {
        Literal(Repr::Allomorph(Arc::from(text), Box::new(number)))
    }

    /// `self / denom` for two real numbers (`<1.5/2>`'s number): a `Rat`
    /// when both are rational, else a `Num`; `None` for any other kind.
    pub fn divided_by(&self, denom: &Literal) -> Option<Literal> {
        if let (Some((n1, d1)), Some((n2, d2))) = (self.ratio(), denom.ratio()) {
            return Some(Literal::big_rat(n1 * d2, d1 * n2));
        }
        Some(Literal::num(self.as_f64()? / denom.as_f64()?))
    }

    /// The parts of a finite rational number.
    fn ratio(&self) -> Option<(BigInt, BigInt)> {
        match &self.0 {
            Repr::Int(n) => Some((BigInt::from(*n), BigInt::from(1))),
            Repr::BigInt(n) => Some(((**n).clone(), BigInt::from(1))),
            Repr::Rat(n, d) if *d != 0 => Some((BigInt::from(*n), BigInt::from(*d))),
            Repr::BigRat(n, d) => Some(((**n).clone(), (**d).clone())),
            _ => None,
        }
    }

    /// A real number as a float.
    fn as_f64(&self) -> Option<f64> {
        match &self.0 {
            Repr::Int(n) => Some(*n as f64),
            Repr::BigInt(n) => n.to_f64(),
            Repr::Num(f) => Some(*f),
            Repr::Rat(n, d) => Some(crate::rational_float::rat_to_f64(*n, *d)),
            Repr::BigRat(n, d) => Some(crate::rational_float::bigrat_to_f64(n, d)),
            _ => None,
        }
    }

    /// The number of an allomorph, or the literal itself for any other kind:
    /// a `rat_number`/`complex_number` term is the plain number its `<...>`
    /// word reads as.
    #[inline]
    pub fn without_allomorph(self) -> Literal {
        match self.0 {
            Repr::Allomorph(_, number) => *number,
            _ => self,
        }
    }

    /// The literal with its sign flipped, for a real number; `None` for any
    /// other kind.
    pub fn negated(&self) -> Option<Literal> {
        Some(Literal(match &self.0 {
            Repr::Int(n) => match n.checked_neg() {
                Some(n) => Repr::Int(n),
                None => Repr::BigInt(Arc::new(-BigInt::from(*n))),
            },
            Repr::BigInt(n) => Repr::BigInt(Arc::new(-&**n)),
            Repr::Num(f) => Repr::Num(-f),
            Repr::Rat(n, d) => Repr::Rat(n.checked_neg()?, *d),
            Repr::BigRat(n, d) => Repr::BigRat(Arc::new(-&**n), Arc::clone(d)),
            Repr::Complex(re, im) => Repr::Complex(-re, -im),
            _ => return None,
        }))
    }

    /// A borrowed view of the literal, for matching on its kind. It names
    /// only what source text can spell, so a reader that matches it does not
    /// depend on the runtime's `Value` (ADR-21905 D2, slice 3b-2b step 4).
    #[inline]
    pub fn view(&self) -> LitView<'_> {
        match &self.0 {
            Repr::Nil => LitView::Nil,
            Repr::Whatever => LitView::Whatever,
            Repr::Bool(b) => LitView::Bool(*b),
            Repr::Int(n) => LitView::Int(*n),
            Repr::BigInt(n) => LitView::BigInt(Arc::clone(n)),
            Repr::Num(f) => LitView::Num(*f),
            Repr::Str(s) => LitView::Str(s),
            Repr::Rat(n, d) => LitView::Rat(*n, *d),
            Repr::BigRat(..) => LitView::BigRat,
            Repr::Complex(re, im) => LitView::Complex(*re, *im),
            Repr::Package(name) => LitView::Package(*name),
            Repr::Pair(key, _) => LitView::Pair(key),
            Repr::EmptyArray => LitView::Array { empty: true },
            Repr::EmptySlip => LitView::Slip { empty: true },
            Repr::Allomorph(text, _) => LitView::Allomorph { text },
            Repr::Version(_) | Repr::Uni(..) | Repr::EmptySet => LitView::Other,
            Repr::Regex(lit) => LitView::Regex {
                adverbs: !lit.is_plain(),
            },
            Repr::Host(value) => value.object().lit_view(),
        }
    }

    /// The literal as a constant expression: a host value stays an
    /// [`Expr::Host`](super::Expr::Host), anything else is an
    /// [`Expr::Literal`](super::Expr::Literal).
    #[inline]
    pub fn into_expr(self) -> super::Expr {
        match self.0 {
            Repr::Host(value) => super::Expr::Host(value),
            _ => super::Expr::Literal(self),
        }
    }

    /// A literal holding a host value.
    #[inline]
    pub fn from_host(value: HostValue) -> Self {
        Literal(Repr::Host(value))
    }

    /// A regex literal.
    #[inline]
    pub fn regex_lit(lit: super::regex_lit::RegexLit) -> Self {
        Literal(Repr::Regex(lit))
    }

    /// A plain regex literal over `pattern`.
    #[inline]
    pub fn regex(pattern: String) -> Self {
        Literal::regex_lit(super::regex_lit::RegexLit::plain(pattern))
    }

    /// The regex this literal holds, if it is one.
    #[inline]
    pub fn as_regex(&self) -> Option<&super::regex_lit::RegexLit> {
        match &self.0 {
            Repr::Regex(lit) => Some(lit),
            _ => None,
        }
    }

    /// The host value this literal holds, if the host built it.
    #[inline]
    pub fn host(&self) -> Option<&HostValue> {
        match &self.0 {
            Repr::Host(value) => Some(value),
            _ => None,
        }
    }

    /// The value of a pair literal.
    #[inline]
    pub fn pair_value(&self) -> Option<Literal> {
        match &self.0 {
            Repr::Pair(_, value) => Some((**value).clone()),
            Repr::Host(value) => value.object().pair_value(),
            _ => None,
        }
    }

    /// The source text of an anonymous `regex`/`token`/`rule` declarator's
    /// literal, if this is one.
    #[inline]
    pub fn regex_declared_source(&self) -> Option<&str> {
        match &self.0 {
            Repr::Regex(lit) => lit.declared_source(),
            Repr::Host(value) => value.object().regex_declared_source(),
            _ => None,
        }
    }

    /// The literal's text, if it is a string.
    #[inline]
    pub fn as_str(&self) -> Option<&str> {
        match &self.0 {
            Repr::Str(s) => Some(s),
            Repr::Host(value) => value.object().as_str(),
            _ => None,
        }
    }

    /// The literal's integer, if it is one that fits in 64 bits.
    #[inline]
    pub fn as_int(&self) -> Option<i64> {
        match &self.0 {
            Repr::Int(n) => Some(*n),
            Repr::Host(value) => value.object().as_int(),
            _ => None,
        }
    }

    /// Whether the literal is `Nil`.
    #[inline]
    pub fn is_nil(&self) -> bool {
        match &self.0 {
            Repr::Nil => true,
            Repr::Host(value) => value.object().is_nil(),
            _ => false,
        }
    }

    /// Whether the literal is a host container (a Scalar).
    #[inline]
    pub fn is_container(&self) -> bool {
        self.host().is_some_and(|host| host.object().is_container())
    }

    /// What a container holds, or the literal itself when it is not one.
    #[inline]
    pub fn deref_container(&self) -> Literal {
        self.host()
            .and_then(|host| host.object().container_content())
            .unwrap_or_else(|| self.clone())
    }
}
