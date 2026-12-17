//! The runtime values of the AST's constant nodes: what a host-side reader
//! (the compiler, the registrations) gets for a literal or a host value in
//! the tree. The tree itself holds no `Value` (ADR-21905 D2).

use crate::ast::{Expr, Stmt};
use crate::value::Value;

impl Stmt {
    /// The constant of an expression statement (`Stmt::Expr` of an
    /// [`Expr::Literal`] or [`Expr::Host`]), as a rule body's regex is held.
    #[inline]
    pub(crate) fn expr_constant(&self) -> Option<Value> {
        match self {
            Stmt::Expr(e) => e.constant_value(),
            _ => None,
        }
    }

    /// Like [`Stmt::expr_constant`], also for a `return` of a constant.
    #[inline]
    pub(crate) fn expr_or_return_constant(&self) -> Option<Value> {
        match self {
            Stmt::Expr(e) | Stmt::Return(e) => e.constant_value(),
            _ => None,
        }
    }
}

impl Expr {
    /// Like [`Expr::constant_value`], also for a literal that keeps its source
    /// spelling ([`Expr::LiteralSrc`]).
    #[inline]
    pub(crate) fn written_constant(&self) -> Option<Value> {
        match self {
            Expr::LiteralSrc(lit, _) => Some(lit.to_value()),
            other => other.constant_value(),
        }
    }

    /// The constant value of a source literal ([`Expr::Literal`]) or of a value
    /// the host put into the tree ([`Expr::Host`]), for readers that treat both
    /// as "a constant" (a parameter default rendered or bound as a value).
    #[inline]
    pub(crate) fn constant_value(&self) -> Option<Value> {
        match self {
            Expr::Literal(lit) => Some(lit.to_value()),
            Expr::Host(host) => Some(host.value().clone()),
            _ => None,
        }
    }
}
