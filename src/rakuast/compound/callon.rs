//! `CALLABLE(args) op= rhs`: a compound assignment through a call whose
//! callee is an expression (`$c()`, `(&e)()`, `&e()`, an immediately called
//! `sub d() { ... }()`), not a named routine (#20494).
//!
//! As for `f() op= rhs` (`expansion.rs`), the call is read for the current
//! value and called again to write through the container the routine
//! returns ([`crate::lvalue_call::assign_callable`]); a routine that returns
//! no container dies with "Cannot modify an immutable value" there.

use super::TMP_INDEX_COUNTER;
use super::op::{CompoundAssignOp, compound_assigned_value_expr};
use crate::ast::{Expr, Stmt};
use std::sync::atomic::Ordering;

/// Whether evaluating `callee` twice is unobservable: a variable or a code
/// variable, possibly parenthesized.
// Cost: O(d), d = parenthesization depth.
fn callee_is_reevaluable(callee: &Expr) -> bool {
    match callee {
        Expr::Var(_) | Expr::CodeVar(_) => true,
        Expr::Grouped(inner) => callee_is_reevaluable(inner),
        _ => false,
    }
}

/// The name an immediately called declaration (`DoStmt(SubDecl)`) installs,
/// which later reads call instead of declaring the routine again.
// Cost: O(d), d = parenthesization depth.
fn declared_routine_name(callee: &Expr) -> Option<crate::symbol::Symbol> {
    match callee {
        Expr::DoStmt(stmt) => match stmt.as_ref() {
            Stmt::SubDecl { name, .. } => Some(*name),
            _ => None,
        },
        Expr::Grouped(inner) => declared_routine_name(inner),
        _ => None,
    }
}

/// Whether `op` short-circuits: it assigns only when the current value does
/// not decide the result (`$x //= $y` is `$x // ($x = $y)`).
// Cost: O(1).
fn short_circuits(op: CompoundAssignOp) -> bool {
    matches!(
        op,
        CompoundAssignOp::KeywordOr
            | CompoundAssignOp::KeywordAnd
            | CompoundAssignOp::LogicalOr
            | CompoundAssignOp::LogicalAnd
            | CompoundAssignOp::DefinedOr
            | CompoundAssignOp::Orelse
            | CompoundAssignOp::Andthen
            | CompoundAssignOp::Notandthen
    )
}

/// The expansion of `callee(args) op= rhs`, where `callee` is evaluated as
/// the first step and `reread` names it for the steps after.
// Cost: O(a + r), a = size of the arguments, r = size of `rhs`.
fn expand_with(
    first: Expr,
    reread: Expr,
    args: Vec<Expr>,
    op: CompoundAssignOp,
    rhs: Expr,
) -> Expr {
    let call = |callee: Expr| Expr::CallOn {
        target: Box::new(callee),
        args: args.clone(),
    };
    if short_circuits(op) {
        // The read comes first, so it evaluates the callee itself.
        return Expr::Binary {
            left: Box::new(call(first)),
            op: op.token_kind(),
            right: Box::new(crate::lvalue_call::assign_callable(
                reread,
                args.clone(),
                rhs,
            )),
            form: Default::default(),
        };
    }
    // `assign_callable` evaluates its callable before the value.
    let value = compound_assigned_value_expr(call(reread), op, rhs);
    crate::lvalue_call::assign_callable(first, args, value)
}

/// `callee(args) op= rhs` (see the module documentation).
// Cost: O(a + r), a = size of the arguments, r = size of `rhs`.
pub(super) fn compound_callon_assign_expr(
    callee: Expr,
    args: Vec<Expr>,
    op: CompoundAssignOp,
    rhs: Expr,
) -> Expr {
    if callee_is_reevaluable(&callee) {
        return expand_with(callee.clone(), callee, args, op, rhs);
    }
    if let Some(name) = declared_routine_name(&callee) {
        // The declaration is evaluated once, in the enclosing scope, and the
        // routine is called by name afterwards.
        return expand_with(callee, Expr::CodeVar(name.resolve()), args, op, rhs);
    }
    // Any other callee is evaluated once, into a temporary.
    let tmp = format!(
        "__mutsu_callee_{}",
        TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
    );
    let body = vec![
        Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name: tmp.clone(),
            expr: callee,
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            bind: None,
            where_constraint: None,
        },
        Stmt::Expr(expand_with(
            Expr::Var(tmp.clone()),
            Expr::Var(tmp),
            args,
            op,
            rhs,
        )),
    ];
    Expr::desugar_block(body)
}
