//! The value an [`Expr::Host`](super::Expr::Host) carries.
//!
//! ADR-21905 D2 separates two kinds of constant in the AST: a
//! [`Literal`](super::Literal) is what source text can spell, and a host value
//! is a runtime object the interpreter put into a tree it built or rewrote (a
//! closure, an instance, a method object, a value computed at run time). The
//! parser never creates one.
//!
//! This is the first step (slice 3b-2b, step 1): a newtype over `Value` that
//! gives those sites their own variant, so the literal type can later become
//! value-free. When the parser moves into its own crate, the representation
//! becomes the opaque word plus vtable that D2 describes.

use crate::value::Value;

/// A runtime value the host placed in an AST. See the module documentation.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
#[serde(transparent)]
pub(crate) struct HostValue(Value);

impl HostValue {
    /// Wraps a runtime value.
    #[inline]
    pub(crate) fn new(value: Value) -> Self {
        HostValue(value)
    }

    /// The wrapped runtime value.
    #[inline]
    pub(crate) fn into_value(self) -> Value {
        self.0
    }

    /// The value the host placed.
    #[inline]
    pub(crate) fn value(&self) -> &Value {
        &self.0
    }
}
