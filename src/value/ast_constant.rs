//! The runtime values of the AST's constant nodes: what a host-side reader
//! (the compiler, the registrations) gets for a literal or a host value in
//! the tree. The tree itself holds no `Value` (ADR-21905 D2).

use crate::ast::{Expr, Stmt};
use crate::value::HostValueExt;
use crate::value::LiteralValueExt;
use crate::value::Value;

/// The runtime side of [`Stmt`] (ADR-21905 slice 8: the syntax crate
/// cannot carry these inherent methods).
pub(crate) trait StmtConstantExt: Sized {
    /// The constant of an expression statement (`Stmt::Expr` of an
    /// [`Expr::Literal`] or [`Expr::Host`]), as a rule body's regex is held.
    fn expr_constant(&self) -> Option<Value>;
    /// Like [`Stmt::expr_constant`], also for a `return` of a constant.
    fn expr_or_return_constant(&self) -> Option<Value>;
}

impl StmtConstantExt for Stmt {
    /// The constant of an expression statement (`Stmt::Expr` of an
    /// [`Expr::Literal`] or [`Expr::Host`]), as a rule body's regex is held.
    #[inline]
    fn expr_constant(&self) -> Option<Value> {
        match self {
            Stmt::Expr(e) => e.constant_value(),
            _ => None,
        }
    }

    /// Like [`Stmt::expr_constant`], also for a `return` of a constant.
    #[inline]
    fn expr_or_return_constant(&self) -> Option<Value> {
        match self {
            Stmt::Expr(e) | Stmt::Return(e) => e.constant_value(),
            _ => None,
        }
    }
}

/// The runtime side of [`Expr`] (ADR-21905 slice 8: the syntax crate
/// cannot carry these inherent methods).
pub(crate) trait ExprConstantExt: Sized {
    /// Like [`Expr::constant_value`], also for a literal that keeps its source
    /// spelling ([`Expr::LiteralSrc`]).
    fn written_constant(&self) -> Option<Value>;
    /// The constant value of a source literal ([`Expr::Literal`]) or of a value
    /// the host put into the tree ([`Expr::Host`]), for readers that treat both
    /// as "a constant" (a parameter default rendered or bound as a value).
    fn constant_value(&self) -> Option<Value>;
}

impl ExprConstantExt for Expr {
    /// Like [`Expr::constant_value`], also for a literal that keeps its source
    /// spelling ([`Expr::LiteralSrc`]).
    #[inline]
    fn written_constant(&self) -> Option<Value> {
        match self {
            Expr::LiteralSrc(lit, _) => Some(lit.to_value()),
            other => other.constant_value(),
        }
    }

    /// The constant value of a source literal ([`Expr::Literal`]) or of a value
    /// the host put into the tree ([`Expr::Host`]), for readers that treat both
    /// as "a constant" (a parameter default rendered or bound as a value).
    #[inline]
    fn constant_value(&self) -> Option<Value> {
        match self {
            Expr::Literal(lit) => Some(lit.to_value()),
            Expr::Host(host) => Some(host.value().clone()),
            _ => None,
        }
    }
}
