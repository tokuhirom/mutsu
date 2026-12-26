//! What a scalar attribute store of a class has to check before it may write
//! the attribute's slot directly (the `$!x = <scalar>` lane of
//! `Interpreter::exec_set_local_attr_fast`).
//!
//! The answer is a function of the attribute's declaration alone, so it is
//! settled once per class layout ([`super::ClassLayout::store_kind`]) instead of
//! being re-derived from the registry on every store.

use super::{Value, ValueView};

/// The declared-type shape of one scalar attribute, as far as a store of an
/// inert scalar value (`Int`, `Num`, `Str`, `Bool`, ...) is concerned.
///
/// A kind never claims more than the general store would conclude: every
/// declaration it cannot describe exactly (a `where` clause, a smiley, an
/// `is Type` trait, any class or role constraint, an `@`/`%` attribute) is
/// [`Self::Decline`], and a store into it takes the general path.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AttrStoreKind {
    /// The general store decides.
    Decline,
    /// No constraint (or `Mu`/`Any`): every inert scalar is accepted as is.
    Untyped,
    /// `int` / `int64`: an `Int` is stored as is.
    NativeInt,
    /// `str`: a `Str` is stored as is.
    NativeStr,
    /// `num` / `num64`: a `Num` is stored as is.
    NativeNum,
    /// `Int`: an `Int` or `BigInt`.
    CoreInt,
    /// `Str`.
    CoreStr,
    /// `Num`.
    CoreNum,
    /// `Bool`.
    CoreBool,
    /// Any other nominal type name (a class or role, `Foo::Bar`), with no
    /// smiley, `where` or `is Type`: whether a value matches needs the
    /// interpreter's type check, so [`Self::accepts`] says no, but a caller
    /// that made that check may store a plain object as is.
    Nominal,
    /// A nominal type with a `:D` smiley (`has UInt:D $.d`), with no `where`
    /// or `is Type`. As for [`Self::Nominal`], [`Self::accepts`] says no, but
    /// a caller that checked the type and that the value is defined may store
    /// a plain object as is.
    Definite,
    /// An untyped `@` attribute with no `where`, smiley, `is Type`, shape or
    /// `is default`: a whole-container assignment (`@!x = ...`) stores the new
    /// contents into the container the slot holds
    /// (`Interpreter::exec_set_local_attr_array_fast`). A scalar store never
    /// matches it.
    PlainArray,
    /// A [`Self::PlainArray`] whose elements have a nominal type
    /// (`has Str @!x`, `has Foo::Bar @!y`): the container the slot holds
    /// carries the type's name, and the store checks each element against it.
    TypedArray,
    /// The `%` twin of [`Self::PlainArray`]: an untyped `%` attribute with no
    /// `where`, smiley, `is Type` or `is default`. An attributive `%`
    /// parameter binds into the container the slot holds
    /// (`Interpreter::bind_named_param_fast`). A scalar store never matches
    /// it.
    PlainHash,
}

impl AttrStoreKind {
    /// The kind of a scalar attribute whose declared constraint is `constraint`
    /// (as `attribute_type_constraint` reports it, smiley excluded).
    // Cost: O(1), a short string compare.
    pub fn classify(constraint: Option<&str>) -> Self {
        match constraint.map(str::trim) {
            None | Some("Mu" | "Any") => Self::Untyped,
            Some("int" | "int64") => Self::NativeInt,
            Some("str") => Self::NativeStr,
            Some("num" | "num64") => Self::NativeNum,
            Some("Int") => Self::CoreInt,
            Some("Str") => Self::CoreStr,
            Some("Num") => Self::CoreNum,
            Some("Bool") => Self::CoreBool,
            Some(name) if is_nominal_spelling(name) => Self::Nominal,
            Some(_) => Self::Decline,
        }
    }

    /// The kind of an `@` attribute with no `where`, smiley, `is Type`, shape
    /// or `is default`, whose declared element type is `constraint`.
    // Cost: O(1), a short string compare.
    pub fn classify_array(constraint: Option<&str>) -> Self {
        match constraint {
            None => Self::PlainArray,
            some => match Self::classify(some) {
                Self::CoreInt | Self::CoreStr | Self::CoreNum | Self::CoreBool | Self::Nominal => {
                    Self::TypedArray
                }
                _ => Self::Decline,
            },
        }
    }

    /// The kind of an attribute of this kind once its type carries a `:D`.
    // Cost: O(1).
    pub fn with_definite_smiley(self) -> Self {
        match self {
            Self::CoreInt | Self::CoreStr | Self::CoreNum | Self::CoreBool | Self::Nominal => {
                Self::Definite
            }
            _ => Self::Decline,
        }
    }

    /// Whether a constraint is declared at all, so that a user `subset` may
    /// have redirected its name.
    // Cost: O(1).
    pub fn is_typed(self) -> bool {
        !matches!(
            self,
            Self::Decline | Self::Untyped | Self::PlainArray | Self::TypedArray | Self::PlainHash
        )
    }

    /// Whether storing `value` (an inert scalar payload) leaves it unchanged
    /// and satisfies the declaration.
    // Cost: O(1).
    pub fn accepts(self, value: &Value) -> bool {
        match self {
            Self::Decline
            | Self::PlainArray
            | Self::TypedArray
            | Self::PlainHash
            | Self::Nominal
            | Self::Definite => false,
            Self::Untyped => true,
            Self::NativeInt => matches!(value.view(), ValueView::Int(_)),
            Self::NativeStr | Self::CoreStr => value.is_str_value(),
            Self::NativeNum | Self::CoreNum => matches!(value.view(), ValueView::Num(_)),
            Self::CoreInt => matches!(value.view(), ValueView::Int(_) | ValueView::BigInt(_)),
            Self::CoreBool => matches!(value.view(), ValueView::Bool(_)),
        }
    }
}

/// Identifier characters and `::` separators only (no smiley, no type
/// arguments, no type capture), not a pinned `CORE::` spelling.
// Cost: O(|name|).
fn is_nominal_spelling(name: &str) -> bool {
    !name.is_empty()
        && !name.starts_with("CORE::")
        && name.split("::").all(|part| {
            part.chars()
                .next()
                .is_some_and(|c| c.is_alphabetic() || c == '_')
                && part
                    .chars()
                    .all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'')
        })
}
