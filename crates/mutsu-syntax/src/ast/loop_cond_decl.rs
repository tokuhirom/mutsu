//! `while my $x { ... }` / `until my $x { ... }`: a loop whose condition is a
//! bare declaration with no initializer.
//!
//! The parser declares the variable once, before the loop, so it is not
//! re-declared (and reset) on every iteration, and re-reads it as the
//! condition: a scopeless `LoopCondDeclGroup([VarDecl, While { cond: $x }])` (or
//! `!$x` for `until`). RakuAST has no such split: the declaration *is* the
//! loop's condition (`Loop::Until(condition => VarDeclaration::Simple)`).
//!
//! The parser keeps the loop with the declaration as its condition
//! (`ParsedStmt::WhileLoop`); its lowering hoists the declaration with
//! [`split_loop_cond_decl`] and [`expand`].

use super::statement_phasers::uninitialized_decl;
use super::{Expr, Literal, Stmt};
use crate::ast_visit::{VisitMut, walk_expr_mut, walk_stmt_mut};

/// `LoopCondDeclGroup([decl, loop])`.
// Cost: O(1).
pub fn expand(decl: Stmt, loop_stmt: Stmt) -> Stmt {
    Stmt::LoopCondDeclGroup(vec![decl, loop_stmt])
}

/// Split an inline no-initializer declaration out of a `while`/`until`
/// condition so it is declared once at loop entry instead of re-declared (and
/// reset to its default) on every iteration. `until my $done { ... CLOSE {
/// $done = True } }` relies on `$done` persisting across iterations.
///
/// Only the no-initializer form is hoisted: `while my $x = expr { }` must keep
/// re-running `= expr` each iteration (that is the whole point of the idiom), so
/// it is left as-is. Returns the hoisted declaration (if any) and the condition
/// to test each iteration (a plain read of the declared variable).
pub fn split_loop_cond_decl(cond: Expr) -> (Option<Stmt>, Expr) {
    if let Expr::DoStmt(boxed) = &cond
        && let Stmt::VarDecl {
            name,
            has_initializer: false,
            constant: None,
            bind: None,
            ..
        } = boxed.as_ref()
    {
        let read = if let Some(rest) = name.strip_prefix('@') {
            Expr::ArrayVar(rest.to_string())
        } else if let Some(rest) = name.strip_prefix('%') {
            Expr::HashVar(rest.to_string())
        } else {
            Expr::Var(name.clone())
        };
        let decl = (**boxed).clone();
        return (Some(decl), read);
    }
    (None, cond)
}

/// The declarations taken out of a loop's condition.
#[derive(Default)]
pub struct HoistedDecls {
    pub declarations: Vec<Stmt>,
    /// The condition still declares something on each pass.
    pub incomplete: bool,
}

/// Take the `my $x = v` out of the condition of a `while` / `until`, which
/// assigns `v` on each pass instead: `$x` is one variable for the whole loop,
/// and a closure of the body holds that one.
// Cost: O(n), n = size of the condition.
pub fn hoist_initialized(cond: &mut Expr) -> HoistedDecls {
    let mut hoisted = HoistedDecls::default();
    hoisted.visit_expr_mut(cond);
    hoisted
}

/// Whether an assignment to the variable `decl` declares does all that running
/// `decl` again would.
// Cost: O(t), t = length of the type's name.
fn is_plain_initialized(decl: &Stmt) -> bool {
    matches!(
        decl,
        Stmt::VarDecl {
            name,
            anonymous: false,
            is_dynamic: false,
            has_initializer: true,
            type_constraint,
            custom_traits,
            marks,
            ..
        } if custom_traits.is_empty()
            && !name.starts_with('&')
            && !marks.bound
            && !marks.shaped
            && !marks.sigilless_decl
            && !marks.method_assign_decl
            && !type_constraint.as_deref().is_some_and(|of| of.contains(':'))
    )
}

impl VisitMut for HoistedDecls {
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        match expr {
            // What a block declares is its own.
            Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::Block(_)
            | Expr::DoBlock { .. }
            | Expr::Gather(_)
            | Expr::Try { .. } => return,
            Expr::DoStmt(stmt) if is_plain_initialized(stmt) => {
                if let Some(decl) = uninitialized_decl(stmt)
                    && let Stmt::VarDecl {
                        name, expr: value, ..
                    } = stmt.as_mut()
                {
                    let value = std::mem::replace(value, Expr::Literal(Literal::NIL));
                    self.declarations.push(decl);
                    *expr = Expr::AssignExpr {
                        name: std::mem::take(name),
                        expr: Box::new(value),
                        is_bind: false,
                    };
                }
            }
            _ => {}
        }
        walk_expr_mut(self, expr);
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        // `my ($a, $b) = v`: the variables, without the temporary for `v`.
        if let Stmt::DestructureGroup(parts) = stmt {
            let declarations = parts.extract_if(.., |part| is_plain_element(part));
            self.declarations.extend(declarations);
        }
        self.incomplete |=
            matches!(stmt, Stmt::VarDecl { name, .. } if name != "@__destructure_tmp__");
        walk_stmt_mut(self, stmt);
    }
}

/// Whether `part` declares one plain variable of a `my (...) = v`.
// Cost: O(t), t = length of the type's name.
fn is_plain_element(part: &Stmt) -> bool {
    matches!(
        part,
        Stmt::VarDecl {
            is_state: false,
            is_our: false,
            has_initializer: false,
            bind: None,
            type_constraint,
            custom_traits,
            marks,
            ..
        } if marks.signature_element
            && custom_traits.is_empty()
            && !marks.sigilless_decl
            && !type_constraint.as_deref().is_some_and(|of| of.contains(':'))
    )
}
