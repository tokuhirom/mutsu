//! A sigilless local, `my \x := EXPR`, in a TRIR body (ADR-20992 B work:
//! JSON::Fast's `my \pairs := associative.list`).
//!
//! The declaration binds `x` to exactly the value `EXPR` produced, container
//! and all, and a sigilless name can never be rebound or assigned. So a
//! read-only slot holding that value IS the binding, and a read of it is
//! admitted anywhere -- unlike a sigilless PARAMETER, whose slot may hold
//! only the value of a container the caller still owns
//! (`compile/sigilless.rs`).
//!
//! That holds only while `EXPR` cannot BE one of this frame's scalar
//! variables: `my \x = $w` makes `x` another name of `$w`, so a later write to
//! `$w` shows through `x`, and `x` handed to an `is rw` parameter hands over
//! `$w` itself. A slot holds a value, not a container, so such a declaration
//! declines the routine ([`TrirCompiler::may_answer_a_variable`]).

use super::TrirCompiler;
use crate::ast::{Expr, Stmt};
use crate::token_kind::TokenKind;
use crate::trir_ir::TrKind;

use super::Binding;

/// Whether the core routine or method `name` answers a view of the variable it
/// is given, through which a store reaches that variable.
// Cost: O(1).
pub(super) fn answers_argument_container(name: &str) -> bool {
    matches!(name, "substr-rw" | "subbuf-rw")
}

impl TrirCompiler<'_> {
    /// Whether a non-lexical statement sequence is the parser's wrapping of
    /// one `my \x := EXPR`.
    // Cost: O(1).
    pub(super) fn is_sigilless_local_decl(stmts: &[Stmt]) -> bool {
        matches!(
            stmts,
            [Stmt::VarDecl {
                name,
                marks,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: false,
                type_constraint: None,
                where_constraint: None,
                bind: None,
                custom_traits,
                ..
            }] if marks.sigilless_decl
                && marks.bound
                && custom_traits.is_empty()
                && !name.starts_with(['$', '@', '%', '&'])
        )
    }

    /// Compile the declaration [`Self::is_sigilless_local_decl`] accepted.
    pub(super) fn compile_sigilless_local(&mut self, decl: &Stmt) -> Option<()> {
        let Stmt::VarDecl { name, expr, .. } = decl else {
            return None;
        };
        if self.may_answer_a_variable(expr) {
            let n = name.clone();
            self.note_decline(|| format!("the term {n}, which may alias a variable"));
            return None;
        }
        let k = self.compile_expr(expr)?;
        self.coerce(k, TrKind::Obj)?;
        let slot = self.alloc(&super::params::sigilless_local_key(name), TrKind::Obj);
        self.store(slot, TrKind::Obj);
        self.readonly_slots.push((slot, TrKind::Obj));
        Some(())
    }

    /// Whether `expr` calls a routine that may answer the container of a
    /// scalar of this frame it is handed: `substr-rw($s, 0, 1)`, a user's
    /// `is rw` / `is raw` sub, or a sub no scope here declares. The other core
    /// routines answer values, and so does a plain sub.
    // Cost: O(n), n = size of the arguments.
    pub(super) fn call_may_answer_its_argument(&self, expr: &Expr) -> bool {
        let expr = expr.peel_parens();
        let (Expr::Call { name, args, .. } | Expr::UserRoutineCall { name, args, .. }) = expr
        else {
            return false;
        };
        let name = name.as_str();
        let answers_values = name.starts_with("nqp::")
            || (mutsu_syntax::core_routine_names::is_core_routine(name)
                && !answers_argument_container(name))
            || (self.binding_of(&format!("&{name}")).is_none()
                && self
                    .answers_value
                    .is_some_and(|known| known(crate::symbol::Symbol::intern(name))));
        !answers_values && args.iter().any(|arg| self.may_answer_a_variable(arg))
    }

    /// Whether evaluating `expr` may answer the container of a scalar this
    /// frame can still write, rather than a value or a container of its own.
    /// An expression kind not known to be safe counts as one that may.
    // ast-walkers: allow -- visits answer positions only; an unknown kind declines
    // Cost: O(n), n = the operands and arguments `expr` may answer unchanged.
    pub(super) fn may_answer_a_variable(&self, expr: &Expr) -> bool {
        match expr {
            Expr::Var(name) => !matches!(
                self.binding_of(name),
                Some(Binding { slot, kind }) if self.slot_is_readonly_param(slot, kind)
            ),
            Expr::Grouped(inner) => self.may_answer_a_variable(inner),
            Expr::Ternary {
                then_expr,
                else_expr,
                ..
            } => self.may_answer_a_variable(then_expr) || self.may_answer_a_variable(else_expr),
            // The operators that answer one of their operands as it is.
            Expr::Binary {
                left,
                op:
                    TokenKind::AndAnd | TokenKind::OrOr | TokenKind::SlashSlash | TokenKind::Ident(_),
                right,
                ..
            } => self.may_answer_a_variable(left) || self.may_answer_a_variable(right),
            // An `is rw` sub may answer the container it was handed.
            Expr::Call { args, .. } | Expr::UserRoutineCall { args, .. } => {
                args.iter().any(|arg| match arg {
                    Expr::Binary {
                        op: TokenKind::FatArrow,
                        right,
                        ..
                    } => self.may_answer_a_variable(right),
                    _ => self.may_answer_a_variable(arg),
                })
            }
            Expr::Binary { .. }
            | Expr::Literal(_)
            | Expr::LiteralSrc(..)
            | Expr::StringInterpolation(_)
            | Expr::BareWord(_)
            | Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::ArrayLiteral(_)
            | Expr::BracketArray(..)
            | Expr::Hash(..)
            | Expr::MethodCall { .. }
            | Expr::Index { .. }
            | Expr::WhateverCurry(..)
            | Expr::Lambda { .. }
            | Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::PostfixOp { .. } => false,
            _ => true,
        }
    }
}
