//! The constant an [`Expr::Literal`](super::Expr::Literal) carries.
//!
//! ADR-21905 D2 makes the AST hold syntax-level literals instead of runtime
//! `Value`s, so the parser can move into a crate that does not depend on the
//! interpreter. This is the first step of that migration (slice 3a): a newtype
//! that still wraps a `Value` and dereferences to it, so every reader keeps
//! working while the constructors are funnelled through one type. Later steps
//! change its representation to a value-free enum and move the readers off
//! `Deref`.

use crate::value::Value;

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

    /// The runtime value this literal stands for.
    #[inline]
    pub(crate) fn value(&self) -> &Value {
        &self.0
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

impl std::ops::Deref for Literal {
    type Target = Value;

    #[inline]
    fn deref(&self) -> &Value {
        &self.0
    }
}

impl std::ops::DerefMut for Literal {
    #[inline]
    fn deref_mut(&mut self) -> &mut Value {
        &mut self.0
    }
}

impl From<Literal> for Value {
    #[inline]
    fn from(literal: Literal) -> Self {
        literal.0
    }
}
