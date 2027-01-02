//! An attribute used through its twigil where no `self` is in scope
//! (`X::Syntax::NoSelf`).

use crate::ast::{Expr, RoutineDeclarator, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};

/// The first attribute that `expr` mentions through its twigil (`$!a`, `$.a`,
/// `@!a`, ...) somewhere a missing `self` makes that an
/// `X::Syntax::NoSelf` error.
// Cost: O(n), n = size of the AST of `expr`.
pub fn attr_twigil_in_expr(expr: &Expr) -> Option<String> {
    let mut scan = AttrTwigilScan::default();
    scan.visit_expr(expr);
    scan.found
}

/// The first attribute (`$!a`, `@.b`) that `stmt` uses through its twigil
/// where no `self` is in scope.
// Cost: O(n), n = size of the AST of `stmt`.
pub fn attr_twigil_in_stmt(stmt: &Stmt) -> Option<String> {
    let mut scan = AttrTwigilScan::default();
    scan.visit_stmt(stmt);
    scan.found
}

/// The walk of [`attr_twigil_in_stmt`] (ADR-0137): every position of a
/// `self`-less body, except the nested declarations that bring a `self` of
/// their own.
#[derive(Default)]
struct AttrTwigilScan {
    found: Option<String>,
    /// The line of the statement the walk is in.
    line: i64,
}

impl<'ast> Visit<'ast> for AttrTwigilScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            _ if self.found.is_some() => {}
            Stmt::SetLine(line, _) => self.line = *line,
            _ if super::method_sub_form::is_sub_form(stmt) => {}
            // A nested method has its own `self` (rakudo accepts
            // `sub f { my method m { $!a } }`); a nested type declares and
            // checks its own attributes; a regex body is diagnosed by the regex
            // compiler ("Attribute '$!a' not available inside of a regex").
            Stmt::MethodDecl { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::AugmentClass { .. } => {}
            Stmt::ProtoDecl {
                is_method: true, ..
            } => {}
            // An initializer runs with the object as its `self`.
            Stmt::HasDecl { .. } => {}
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            _ if self.found.is_some() => {}
            // A method literal (`method { $!a }`, `anon method m { }`) has its
            // own `self` too.
            Expr::AnonSubParams {
                declarator: RoutineDeclarator::Method | RoutineDeclarator::Submethod,
                ..
            } => {}
            _ => walk_expr(self, expr),
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        // A `$` variable is spelled without its sigil, an `@`/`%` one too,
        // and an assignment target with it (`@!a = ...`).
        let (sigil, name) = match kind {
            NameKind::Var => ('$', name),
            NameKind::ArrayVar => ('@', name),
            NameKind::HashVar => ('%', name),
            NameKind::AssignTarget => match name.chars().next() {
                Some(sigil @ ('@' | '%')) => (sigil, &name[1..]),
                _ => ('$', name),
            },
            _ => return,
        };
        // A bare "!" is `$!` (the error variable, e.g. from a no-argument
        // `die`/`fail`), not the `$!attr` private-twigil form.
        let mut chars = name.chars();
        if matches!(chars.next(), Some('.' | '!'))
            && chars.next().is_some_and(|c| c.is_alphabetic() || c == '_')
        {
            self.found = Some(format!("{sigil}{name}"));
        }
    }
}

/// The first attribute the mainline `stmts` uses where no `self` is in scope,
/// and the line of the statement that does.
// Cost: O(n), n = size of the unit outside its types and methods.
pub fn mainline_attr_twigil(stmts: &[Stmt]) -> Option<(String, i64)> {
    let mut scan = AttrTwigilScan::default();
    scan.visit_stmts(stmts);
    scan.found.map(|variable| (variable, scan.line))
}
