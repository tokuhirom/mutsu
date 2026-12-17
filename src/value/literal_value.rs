//! The runtime side of an AST [`Literal`]: the `Value` each kind stands for,
//! and the conversion from a `Value` back into a literal. The parser builds
//! literals without naming `Value` (ADR-21905 D2); the compiler and other
//! host-side consumers turn them into values here.

use crate::ast::HostValue;
use crate::ast::literal::{Literal, Repr};
use crate::value::HostValueExt;
use crate::value::RegexLitValueExt;
use crate::value::{Value, ValueMap, ValueView, make_rat};
use std::sync::Arc;

/// The runtime side of [`Literal`] (ADR-21905 slice 8: the syntax crate
/// cannot carry these inherent methods).
pub(crate) trait LiteralValueExt: Sized {
    /// A runtime value as a host literal, whatever its kind: what the host
    /// hands the parser across the parse-time seam keeps being the object it
    /// is (an `Expr::Host` where the tree places it).
    fn hosted(value: Value) -> Self;
    fn to_value(&self) -> Value;
    /// The literal's truthiness (`so`).
    fn truthy(&self) -> bool;
    /// The literal's type name (`Int`, `Str`, `Rat`, ...).
    fn type_name(&self) -> String;
    /// The literal's string form (`Str` coercion).
    fn to_string_value(&self) -> String;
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

    /// The literal's truthiness (`so`).
    #[inline]
    fn truthy(&self) -> bool {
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
    fn type_name(&self) -> String {
        crate::value::what_type_name(&self.to_value())
    }

    /// The literal's string form (`Str` coercion).
    #[inline]
    fn to_string_value(&self) -> String {
        match &self.0 {
            Repr::Str(s) => s.to_string(),
            Repr::Int(n) => n.to_string(),
            _ => self.to_value().to_string_value(),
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
            (Repr::Str(a), ValueView::Str(_)) if let Some(b) = self.as_str() => **a == *b,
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
