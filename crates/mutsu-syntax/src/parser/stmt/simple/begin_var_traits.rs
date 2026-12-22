//! A user variable trait runs when the parser finishes its declaration
//! (ADR-20166, #20166).
//!
//! rakudo applies a `trait_mod:<is>(Variable ...)` handler while the
//! declaring block compiles, so the handler sees what the `BEGIN`s ahead of
//! the declaration left, and a `BEGIN` after it sees what the handler did.
//! The BEGIN-time prologue lifts the application to the declaration's
//! position (`begin_prologue::nested::var_traits`), which keeps every later
//! `BEGIN` of the unit in the prologue too. Here the parser hands the same
//! lifted application to the loader as a parse-time `BEGIN` over the
//! declared variable, which it reaches as such a `BEGIN` reaches the
//! variables of its scope: the unit pad at the top level, a parse-time copy
//! whose static value the declaration starts from in a nested block. A
//! declaration the loader does not take keeps its traits for the prologue.

use crate::ast::Stmt;

use super::begin_at_parse::{UnitBegin, run_unit_begin};

/// `stmt`, a statement of the current scope the parser just finished, as
/// the statements the scope keeps for it: a declaration with user variable
/// traits whose application the loader ran now becomes its static half, the
/// replay of what the application left in the variable, and the phasers that
/// replay the ones the handlers filed through `Variable.block.add_phaser`.
/// Any other statement is itself alone. `Err` carries the message of a
/// handler that died: the unit's compile fails at the declaration.
/// A variable a trait argument declares is a declaration of its own ahead of
/// them all (#22508).
// Cost: O(n) besides the loader's run, n = size of the declaration.
pub(in crate::parser) fn run_var_traits(mut stmt: Stmt) -> Result<Vec<Stmt>, String> {
    if crate::parser::in_fragment_parse() || !crate::compile_time_loader::installs_at_parse() {
        return Ok(vec![stmt]);
    }
    let mut out = crate::var_trait_lift::hoist_argument_decls(&mut stmt);
    for decl in &out {
        note_declared(decl);
    }
    out.extend(apply_var_traits(stmt)?);
    Ok(out)
}

/// `decl`'s variable is the scope's from here on, which a trait application
/// reaches as a `BEGIN` after the declaration does.
fn note_declared(decl: &Stmt) {
    if super::in_nested_scope() {
        super::begin_scope_vars::note_scope_statement(decl);
    } else {
        super::begin_at_parse::note_unit_var(decl);
    }
}

/// [`run_var_traits`] for a declaration whose trait arguments declare nothing.
fn apply_var_traits(stmt: Stmt) -> Result<Vec<Stmt>, String> {
    let Some((name, applied)) = crate::var_trait_lift::liftable_traits(&stmt, true) else {
        return Ok(vec![stmt]);
    };
    // A routine body's declaration reports its routine as the variable's
    // `.block`, which the parse does not track; a package body's applies its
    // traits when the package's body runs (`lift_package_var_traits`); a role
    // body is a `Sub`, whose traits run once per role (#14532).
    if super::statement_package().is_some()
        || in_role_body()
        || super::current_scope_is_routine_body()
    {
        return Ok(vec![stmt]);
    }
    let mut decl = stmt.clone();
    crate::var_trait_lift::strip_user_traits(&mut decl);
    note_declared(&decl);
    let site = crate::var_trait_lift::next_parse_site();
    let is_our = crate::var_trait_lift::declares_our(&stmt);
    let body = crate::var_trait_lift::trait_body(&name, &applied, &site, "Block", is_our);
    match run_unit_begin(&body, false) {
        // (The loader keeps both forms only for a statement-form one.)
        UnitBegin::Ran(mut replay) | UnitBegin::RanReplayUnsafe(mut replay) => {
            // A nested one's replay ends with the value its block gave,
            // which the declaration does not use.
            if matches!(
                replay.last(),
                Some(Stmt::Expr(
                    crate::ast::Expr::Literal(_) | crate::ast::Expr::Host(_)
                ))
            ) {
                replay.pop();
            }
            // A handler that assigned through `.var` left a plain value in
            // the scalar's copy: the variable keeps a container of its own,
            // holding that value, rather than being bound to the value.
            for stmt in &mut replay {
                if let Stmt::Assign {
                    name: var, expr, ..
                } = stmt
                    && *var == name
                    && !name.starts_with(['@', '%'])
                    && let Some(value) = expr.constant_literal()
                    && !value.is_container()
                    && let Some(cell) = crate::ast::host_factory::scalar_cell(
                        &crate::ast::host_factory::ScalarCell {
                            shown_name: &format!("${name}"),
                            constraint: None,
                            value,
                            default: None,
                        },
                    )
                {
                    *expr = cell.into_expr();
                }
            }
            let mut out = crate::var_trait_lift::entry_phasers(&name, &site);
            out.push(decl);
            if !replay.is_empty() {
                out.push(Stmt::Phaser {
                    spans: None,
                    kind: crate::ast::PhaserKind::Begin,
                    body: replay,
                    condition: None,
                    end_index: None,
                    bare: false,
                    scope: 0,
                });
            }
            Ok(out)
        }
        UnitBegin::Failed(message) => Err(message),
        UnitBegin::Kept | UnitBegin::Declared(_) | UnitBegin::RanKept(..) => Ok(vec![stmt]),
    }
}

thread_local! {
    /// The role bodies that enclose the parse position, innermost last: each
    /// role's full name, and the depth of the package path its body opened at.
    static ROLE_BODIES: std::cell::RefCell<Vec<(String, usize)>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

/// Whether the parse position is inside a role body.
// Cost: O(1).
fn in_role_body() -> bool {
    ROLE_BODIES.with(|r| !r.borrow().is_empty())
}

/// The innermost role body around the parse position: the role's full name
/// and the depth of the package path its body opened at.
// Cost: O(|name|).
pub(in crate::parser) fn innermost_role_body() -> Option<(String, usize)> {
    ROLE_BODIES.with(|r| r.borrow().last().cloned())
}

/// Held while the parser reads a role body (see [`enter_role_body`]).
pub(in crate::parser) struct RoleBodyGuard(());

impl Drop for RoleBodyGuard {
    fn drop(&mut self) {
        ROLE_BODIES.with(|r| {
            r.borrow_mut().pop();
        });
    }
}

/// Mark the parse position as inside the body of the role `full_name` until
/// the guard drops: a variable trait there keeps its owner (`Sub`) for the
/// prologue, and a parse-time `BEGIN` there names the role as `$?PACKAGE`.
// Cost: O(|full_name|).
pub(in crate::parser) fn enter_role_body(full_name: String, package_depth: usize) -> RoleBodyGuard {
    ROLE_BODIES.with(|r| r.borrow_mut().push((full_name, package_depth)));
    RoleBodyGuard(())
}
