//! The numeric types that are no plain core one: an enum, a class with a
//! numeric parent (`class MI is Int`), a role that does `Real`, and the core's
//! `Order`, `Duration`, `IntStr`. No number is written as a value of one, so a
//! literal stored in such a variable is refused where it is written.

use super::Ctx;
use super::literal_type::{NumericType, written_type};
use crate::ast::{Expr, Stmt};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// The core type at the root of a declared numeric type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Lineage {
    Int,
    Num,
    Rat,
    FatRat,
    Complex,
    /// Only the role.
    Real,
    /// Only the role.
    Numeric,
}

impl Lineage {
    // Cost: O(1).
    fn named(name: &str) -> Option<Self> {
        Some(match name {
            "Int" => Lineage::Int,
            "Num" => Lineage::Num,
            "Rat" => Lineage::Rat,
            "FatRat" => Lineage::FatRat,
            "Complex" => Lineage::Complex,
            "Real" => Lineage::Real,
            "Numeric" => Lineage::Numeric,
            _ => return None,
        })
    }

    // Cost: O(1).
    fn name(self) -> &'static str {
        match self {
            Lineage::Int => "Int",
            Lineage::Num => "Num",
            Lineage::Rat => "Rat",
            Lineage::FatRat => "FatRat",
            Lineage::Complex => "Complex",
            Lineage::Real => "Real",
            Lineage::Numeric => "Numeric",
        }
    }
}

/// What a declared numeric type is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum NumericKind {
    Class(Lineage),
    /// By the type of its values.
    Enum(Lineage),
    Role(Lineage),
}

impl NumericKind {
    // Cost: O(1).
    fn lineage(self) -> Lineage {
        match self {
            NumericKind::Class(l) | NumericKind::Enum(l) | NumericKind::Role(l) => l,
        }
    }

    /// The type that takes both values of this one, called `name`, and
    /// numbers of the core type `written`.
    // Cost: O(1).
    pub(super) fn common_type(self, name: &'static str, written: &'static str) -> &'static str {
        match self {
            NumericKind::Role(_) => name,
            _ if self.lineage().name() == written => written,
            NumericKind::Enum(_) => "Cool",
            NumericKind::Class(Lineage::FatRat) if written == "Rat" => "Rational",
            NumericKind::Class(Lineage::Complex | Lineage::Numeric) => "Numeric",
            NumericKind::Class(_) if written == "Complex" => "Numeric",
            NumericKind::Class(_) => "Real",
        }
    }
}

/// The core types of this sort.
// Cost: O(e), e = the core's enums.
pub(super) fn core_numeric_kind(name: &str) -> Option<NumericKind> {
    Some(match name {
        "ProtocolType" | "SocketType" => NumericKind::Enum(Lineage::Int),
        "Duration" | "Instant" => NumericKind::Class(Lineage::Real),
        "IntStr" => NumericKind::Class(Lineage::Int),
        "NumStr" => NumericKind::Class(Lineage::Num),
        "RatStr" => NumericKind::Class(Lineage::Rat),
        "ComplexStr" => NumericKind::Class(Lineage::Complex),
        "Real" => NumericKind::Role(Lineage::Real),
        "Numeric" => NumericKind::Role(Lineage::Numeric),
        "Rational" => NumericKind::Role(Lineage::Rat),
        _ => {
            let core = crate::builtin_enum_consts::ENUMS;
            let known = core.iter().any(|known| known.name == name);
            return known.then_some(NumericKind::Enum(Lineage::Int));
        }
    })
}

/// The type of an enum's values, by its first: `None` when that takes running
/// the program or is no number.
// Cost: O(1).
fn enum_lineage(base_type: Option<&str>, variants: &[(String, Option<Expr>)]) -> Option<Lineage> {
    if let Some(base) = base_type {
        return Lineage::named(base);
    }
    match variants.first() {
        None => Some(Lineage::Int),
        Some((name, None)) => (!name.starts_with("__")).then_some(Lineage::Int),
        Some((name, Some(_))) if name.starts_with("__") => None,
        Some((
            _,
            Some(Expr::Unary {
                op: TokenKind::Minus,
                expr,
                ..
            }),
        )) => Lineage::named(written_type(expr)?),
        Some((_, Some(value))) => Lineage::named(written_type(value)?),
    }
}

impl Ctx {
    /// The numeric type `stmt` declares, with the name messages give an enum.
    // Cost: O(a * (d + p) + b), a = ancestors named, d = lexical scope depth,
    // p = nesting of the package, b = the body's statements.
    pub(super) fn declared_numeric(&self, stmt: &Stmt) -> Option<(NumericKind, Symbol)> {
        match stmt {
            Stmt::EnumDecl {
                name,
                variants,
                base_type,
                ..
            } => {
                let shown = match name.as_str() {
                    anonymous if anonymous.starts_with("__") => Symbol::intern(""),
                    _ => *name,
                };
                let lineage = enum_lineage(base_type.as_deref(), variants)?;
                Some((NumericKind::Enum(lineage), shown))
            }
            Stmt::ClassDecl {
                name,
                parents,
                does_parents,
                body,
                ..
            } => {
                let parent = parents.iter().find_map(|p| self.lineage_of(p));
                let role = || does_parents.iter().find_map(|r| self.lineage_of(r));
                let lineage = parent.or_else(role).or_else(|| self.role_lineage(body))?;
                Some((NumericKind::Class(lineage), *name))
            }
            Stmt::RoleDecl { name, body, .. } => {
                Some((NumericKind::Role(self.role_lineage(body)?), *name))
            }
            _ => None,
        }
    }

    /// The numeric role the `does` declarations of `body` name.
    // Cost: O(b + r * (d + p)), b = statements, r = roles named, d = lexical
    // scope depth, p = nesting of the package.
    fn role_lineage(&self, body: &[Stmt]) -> Option<Lineage> {
        body.iter().find_map(|stmt| match stmt {
            Stmt::DoesDecl { name, .. } => self.lineage_of(name.as_str()),
            _ => None,
        })
    }

    /// The core type an ancestor called `name` stems from.
    // Cost: O(d + p), d = lexical scope depth, p = nesting of the package.
    fn lineage_of(&self, name: &str) -> Option<Lineage> {
        match self.numeric_type(name)? {
            NumericType::Declared(kind, _) => Some(kind.lineage()),
            core => Lineage::named(core.name()),
        }
    }
}
