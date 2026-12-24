//! The value a `CATCH` / `CONTROL` handler reads from a typed `my` its block
//! had not reached yet. Rakudo creates every container of a block on entry, so
//! `{ die "a"; my Int $x = 3; CATCH { default { $x } } }` reads `Int`. mutsu
//! gives a declaration its container when it runs, so the ones a handler names
//! are declared once more, without their initializer, at the head of the body.

use super::Compiler;
use super::body_scans::handler_names_variable;
use crate::ast::{Expr, Stmt};

impl Compiler {
    /// Declare, ahead of the protected `body`, the typed and defaulted `my`
    /// variables of its own statement list that one of the `handlers` names.
    // Cost: O(d * h + b), d = declarations of the body, h = size of the
    // handlers, b = statements of the body. Compile time only.
    pub(super) fn predeclare_handler_visible(&mut self, body: &[Stmt], handlers: &[&[Stmt]]) {
        for decl in handler_visible_decls(body, handlers) {
            self.compile_stmt(&decl);
        }
    }
}

// Cost: as `Compiler::predeclare_handler_visible`.
fn handler_visible_decls(body: &[Stmt], handlers: &[&[Stmt]]) -> Vec<Stmt> {
    let mut out = Vec::new();
    // The first statement cannot be preceded by a throw, unless its own
    // initializer throws, which leaves the variable just as undeclared.
    for stmt in body {
        match stmt {
            Stmt::GroupDecl(group) | Stmt::DestructureGroup(group) => {
                for stmt in group {
                    out.extend(bare_declaration(stmt, body, handlers));
                }
            }
            stmt => out.extend(bare_declaration(stmt, body, handlers)),
        }
    }
    out
}

/// `my T $x = EXPR` as `my T $x`, when a handler can tell it from `Any`.
// Cost: O(h + b), as above.
fn bare_declaration(stmt: &Stmt, body: &[Stmt], handlers: &[&[Stmt]]) -> Option<Stmt> {
    let Stmt::VarDecl {
        name,
        anonymous: false,
        type_constraint,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        custom_traits,
        constant: None,
        ..
    } = stmt
    else {
        return None;
    };
    if name.starts_with(['@', '%', '&'])
        || custom_traits.iter().any(|(name, _)| name != "default")
        || (type_constraint.is_none() && custom_traits.is_empty())
        || !handlers
            .iter()
            .any(|handler| handler_names_variable(handler, name))
    {
        return None;
    }
    // `my Int:D $x` needs an initializer, and reads as `Int` without one.
    let constraint = type_constraint.as_deref().map(|constraint| {
        constraint
            .strip_suffix(":D")
            .or_else(|| constraint.strip_suffix(":U"))
            .unwrap_or(constraint)
    });
    // A type the body declares itself does not exist yet at its head.
    if constraint.is_some_and(|name| body.iter().any(|stmt| declares_type(stmt, name))) {
        return None;
    }
    let mut decl = stmt.clone();
    if let Stmt::VarDecl {
        expr,
        type_constraint,
        has_initializer,
        bind,
        where_constraint,
        ..
    } = &mut decl
    {
        *expr = Expr::Literal(crate::ast::Literal::NIL);
        *type_constraint = constraint.map(str::to_string);
        *has_initializer = false;
        *bind = None;
        *where_constraint = None;
    }
    Some(decl)
}

// Cost: O(1).
fn declares_type(stmt: &Stmt, constraint: &str) -> bool {
    match stmt {
        Stmt::ClassDecl { name, .. }
        | Stmt::RoleDecl { name, .. }
        | Stmt::SubsetDecl { name, .. }
        | Stmt::EnumDecl { name, .. } => constraint.starts_with(&name.resolve()),
        _ => false,
    }
}
