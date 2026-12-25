//! The runtime side of an AST [`Literal`]: the `Value` each kind stands for,
//! and the conversion from a `Value` back into a literal. The parser builds
//! literals without naming `Value` (ADR-21905 D2); the compiler and other
//! host-side consumers turn them into values here.

use crate::ast::HostValue;
use crate::ast::literal::{Literal, Repr};
use crate::value::HostValueExt;
use crate::value::RegexLitValueExt;
use crate::value::{EnumValue, Value, ValueMap, ValueView, make_rat};
use std::sync::Arc;

/// The runtime side of [`Literal`] (ADR-21905 slice 8: the syntax crate
/// cannot carry these inherent methods).
pub trait LiteralValueExt: Sized {
    /// A runtime value as a host literal, whatever its kind: what the host
    /// hands the parser across the parse-time seam keeps being the object it
    /// is (an `Expr::Host` where the tree places it).
    fn hosted(value: Value) -> Self;
    fn to_value(&self) -> Value;
    /// Consumes the literal, returning its runtime value.
    fn into_value(self) -> Value;
}

impl LiteralValueExt for Literal {
    /// A runtime value as a host literal, whatever its kind: what the host
    /// hands the parser across the parse-time seam keeps being the object it
    /// is (an `Expr::Host` where the tree places it).
    #[inline]
    fn hosted(value: Value) -> Self {
        Literal::from_host(HostValue::new(value))
    }

    /// The runtime value this literal stands for, owned: what a host-side
    /// consumer (an import list, a slang host, the compiler) is handed.
    // Cost: O(1) for scalar kinds; O(text) for a version or an allomorph.
    fn to_value(&self) -> Value {
        match &self.0 {
            Repr::Nil => Value::NIL,
            Repr::Whatever => Value::WHATEVER,
            Repr::Bool(b) => Value::truth(*b),
            Repr::Int(n) => Value::int(*n),
            Repr::BigInt(n) => Value::bigint_arc(Arc::clone(n)),
            Repr::Num(f) => Value::num(*f),
            Repr::Str(s) => Value::str_from(s),
            Repr::Rat(n, d) => make_rat(*n, *d),
            Repr::BigRat(n, d) => Value::bigrat((**n).clone(), (**d).clone()),
            Repr::Complex(re, im) => Value::complex(*re, *im),
            Repr::Version(text) => Value::version_from_str(text),
            Repr::Package(name) => Value::package(*name),
            Repr::Pair(key, value) => Value::pair(key.to_string(), value.to_value()),
            Repr::Uni(form, text) => Value::uni(form.to_string(), text.to_string()),
            Repr::EmptySet => Value::set(std::collections::HashSet::new()),
            Repr::EmptyArray => Value::real_array(Vec::new()),
            Repr::EmptySlip => Value::slip_arc(Arc::new(Vec::new())),
            Repr::Allomorph(text, number) => {
                let mut mixins = ValueMap::default();
                mixins.insert("Str".to_string(), Value::str_from(text));
                Value::mixin(number.to_value(), mixins)
            }
            Repr::Regex(lit) => lit.to_value(),
            Repr::Host(value) => value.value().clone(),
        }
    }

    /// Consumes the literal, returning its runtime value.
    #[inline]
    fn into_value(self) -> Value {
        match self.0 {
            Repr::Host(value) => value.into_value(),
            _ => self.to_value(),
        }
    }
}

/// The runtime's answers about a literal (`Str`, `so`, `.^name`).
static LITERAL_HOST: crate::ast::literal::LiteralHost = crate::ast::literal::LiteralHost {
    to_string: |lit| lit.to_value().to_string_value(),
    truthy: |lit| lit.to_value().truthy(),
    type_name: |lit| crate::value::what_type_name(&lit.to_value()),
    to_num: |lit| lit.to_value().to_f64(),
};

/// Install the runtime's answers about literals.
// Cost: O(1).
pub fn install_literal_host() {
    crate::ast::literal::install_literal_host(&LITERAL_HOST);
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

/// A literal parameter's check against an argument (`multi f(0)`,
/// `:('greet', $n)`): the value equality the literal's value has, without
/// building that value for the common scalar kinds.
impl PartialEq<Literal> for Value {
    // Cost: O(1) for an Int, Bool or Nil literal; O(|text|) for a string;
    // O(1) plus building the value for any other kind.
    fn eq(&self, other: &Literal) -> bool {
        match (&other.0, self.view()) {
            (Repr::Int(a), ValueView::Int(b)) => *a == b,
            // Everything else that is an Int matches by its number: a Bool, an
            // element of an Int enum, an instance of a subclass.
            (Repr::Int(a), ValueView::Bool(b)) => *a == i64::from(b),
            (
                Repr::Int(a),
                ValueView::Enum {
                    value: EnumValue::Int(b),
                    ..
                },
            ) => a == b,
            (Repr::Int(a), ValueView::Instance { attributes, .. }) => attributes
                .as_map()
                .get(crate::symbol::wk::int_payload())
                .is_some_and(|n| matches!(n.view(), ValueView::Int(b) if *a == b)),
            (Repr::Str(a), ValueView::Str(_)) if let Some(b) = self.as_str() => **a == *b,
            // An allomorph is a `Str` too: `multi f("5")` takes `<5>`.
            (Repr::Str(a), ValueView::Mixin(_, overrides))
                if let Some(b) = overrides.get("Str").and_then(Value::as_str) =>
            {
                **a == *b
            }
            (Repr::Host(host), _) => self == host.value(),
            _ => *self == other.to_value(),
        }
    }
}

impl From<Literal> for Value {
    #[inline]
    fn from(literal: Literal) -> Self {
        literal.into_value()
    }
}
