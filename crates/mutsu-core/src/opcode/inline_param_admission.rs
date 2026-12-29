//! Core parameter types whose check a light call answers from the argument's
//! shape alone, beyond the scalar types of [`super::FastParamType`]: a
//! container type (`Positional:D $w`), and a coercion to a core scalar type
//! (`Real() :$value`) given a value that already is one.
//!
//! Only a "yes" is answered here. Any other argument (an object that does the
//! role, a value that has to be converted) takes the general binder.

use super::{FastParamCheck, FastParamType, TypeSmiley};
use crate::predicate_shape::TopicIntCompare;
use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

/// What a parameter's type admits by shape; see the module docs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InlineParamAdmission {
    Positional,
    Associative,
    List,
    Array,
    Hash,
    /// `Callable` or `Code`: a routine or a block.
    Code,
    /// `T()` with `T` this core scalar type: the coercion is the identity on
    /// a defined value of `T`.
    Identity(FastParamType),
    /// The enum registered under `key`: a value of it, or its type object
    /// when the constraint has no `:D`.
    Enum {
        key: Symbol,
        type_object: bool,
    },
    /// A subset of `Int` (or of a type every `Int` is) made of one comparison
    /// with an integer literal: `subset P of Int where * > 0`. The caller asks
    /// first that no user infix operator could be the comparison.
    IntCompare(TopicIntCompare),
}

impl InlineParamAdmission {
    /// The admission of the constraint spelled `tc`, a `:D` included.
    // Cost: O(n), n = the spelling's length.
    pub fn of(tc: &str) -> Option<Self> {
        if let Some(base) = identity_coercion_base(tc) {
            return FastParamType::of(base).map(Self::Identity);
        }
        match tc.strip_suffix(":D").unwrap_or(tc) {
            "Positional" => Some(Self::Positional),
            "Associative" => Some(Self::Associative),
            "List" => Some(Self::List),
            "Array" => Some(Self::Array),
            "Hash" => Some(Self::Hash),
            "Callable" | "Code" => Some(Self::Code),
            _ => None,
        }
    }

    /// Whether `val` is seen, by its shape, to satisfy the type as it is.
    /// `false` also when the shape does not tell.
    // Cost: O(1).
    pub fn admits(self, val: &Value) -> bool {
        let val = val.descalarize();
        match self {
            Self::Positional | Self::List => {
                matches!(val.view(), ValueView::Array(_, kind) if !kind.is_lazy())
            }
            Self::Array => {
                matches!(val.view(), ValueView::Array(_, kind)
                    if kind.is_real_array() && !kind.is_lazy())
            }
            Self::Associative => val.is_hash_view_value(),
            Self::Enum { key, type_object } => match val.view() {
                ValueView::Enum { enum_type, .. } => enum_type == key,
                ValueView::Package(name) => type_object && name == key,
                _ => false,
            },
            Self::Hash => {
                matches!(val.view(), ValueView::Hash(h) if h.declared_type.is_none())
            }
            Self::Code => matches!(val.view(), ValueView::Sub(_)),
            Self::IntCompare(cmp) => {
                matches!(val.view(), ValueView::Int(n) if cmp.accepts(n))
            }
            Self::Identity(kind) => match (kind, val.view()) {
                (FastParamType::Int, ValueView::Int(_) | ValueView::BigInt(_))
                | (FastParamType::Num, ValueView::Num(_))
                | (FastParamType::Rat, ValueView::Rat(..))
                | (FastParamType::Str, ValueView::Str(_))
                | (FastParamType::Bool, ValueView::Bool(_)) => true,
                (FastParamType::Numeric | FastParamType::Real, _) => {
                    super::fast_param_check::assisted_inline_answer(val, kind) == Some(true)
                }
                _ => false,
            },
        }
    }
}

/// `T` of a coercion spelled `T()` or `T:D()` (which the parser writes
/// `T(Any)`, `T:D(Any)`), when `T` is a core scalar type whose defined values
/// the coercion hands back unchanged.
// Cost: O(n), n = the spelling's length.
pub fn identity_coercion_base(tc: &str) -> Option<&str> {
    let base = tc.strip_suffix("(Any)").or_else(|| tc.strip_suffix("()"))?;
    // `T:D()` asks for a defined `T`, which is all that is admitted.
    let base = base.strip_suffix(":D").unwrap_or(base);
    matches!(
        base,
        "Int" | "Num" | "Rat" | "Str" | "Bool" | "Real" | "Numeric"
    )
    .then_some(base)
}

impl FastParamCheck {
    /// The check a named parameter typed `T()` runs on a value the call has
    /// already found to be a `T` ([`InlineParamAdmission::admits`]).
    // Cost: O(n), n = the spelling's length.
    pub fn of_identity_coercion(tc: &str) -> Option<Self> {
        let base = identity_coercion_base(tc)?;
        Some(Self::Fast {
            kind: FastParamType::of(base)?,
            name_sym: crate::symbol::Symbol::intern(base),
            smiley: Some(TypeSmiley::Definite),
        })
    }
}
