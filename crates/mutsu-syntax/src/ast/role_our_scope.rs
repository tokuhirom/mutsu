//! `our`-scoped declarations inside a role.
//!
//! The package a role body declares into is known only when the role is
//! composed, so rakudo refuses every declaration that installs a package
//! symbol there, at any depth: `role R { method m { our $x = 1 } }`, `role R {
//! method m { class C { } } }` (`X::Declaration::OurScopeInRole`). A type or
//! package declared with `my` or `anon` is a package of its own, and what it
//! holds is its business.

use super::{Expr, PackageKind, Stmt, SubScope};
use crate::ast_visit::{Visit, walk_expr, walk_stmt, walk_stmts};
use crate::regex_tree::RegexDeclKind;
use crate::symbol::Symbol;

/// The kind of the first `our`-scoped declaration in the role body `body`, as
/// rakudo's message names it (`"variable"`, `"class"`, ...).
// Cost: O(n), n = size of `body`.
pub fn first_our_scoped_in_role(body: &[Stmt]) -> Option<&'static str> {
    let mut scan = OurScoped::default();
    walk_stmts(&mut scan, body);
    scan.found
}

#[derive(Default)]
struct OurScoped {
    found: Option<&'static str>,
}

/// Whether the declaration was written without a name (`enum <a b>`, `class {
/// }`, `subset :: of Int`) or with `anon`, whose name carries a NUL and a
/// number: it installs no symbol.
// Cost: O(n), n = the length of the name.
fn is_anonymous(name: Symbol) -> bool {
    name.with_str(|name| name.is_empty() || name.starts_with("__") || name.contains('\0'))
}

/// What `stmt` itself declares into the package around it.
// Cost: O(1).
fn our_scoped_kind(stmt: &Stmt) -> Option<&'static str> {
    match stmt {
        Stmt::ClassDecl {
            name,
            is_lexical: false,
            is_grammar,
            ..
        } if !is_anonymous(*name) => Some(if *is_grammar { "grammar" } else { "class" }),
        Stmt::RoleDecl {
            name,
            is_lexical: false,
            ..
        } if !is_anonymous(*name) => Some("role"),
        Stmt::SubsetDecl {
            name, is_my: false, ..
        } if !is_anonymous(*name) => Some("subset"),
        Stmt::EnumDecl {
            name, is_my: false, ..
        } if !is_anonymous(*name) => Some("enum"),
        Stmt::Package {
            name,
            is_my: false,
            kind,
            ..
        } if !is_anonymous(*name) => Some(match kind {
            PackageKind::Module => "module",
            _ => "package",
        }),
        Stmt::VarDecl {
            is_our: true,
            constant,
            ..
        } => Some(if constant.is_some() {
            "constant"
        } else {
            "variable"
        }),
        Stmt::HasDecl { is_our: true, .. } => Some("variable"),
        Stmt::SubDecl {
            scope: SubScope::Our,
            ..
        }
        | Stmt::ProtoDecl { is_our: true, .. } => Some("sub"),
        Stmt::MethodDecl { is_our: true, .. } => Some("method"),
        Stmt::TokenDecl {
            is_our: true,
            regex_kind,
            ..
        } => Some(match regex_kind {
            RegexDeclKind::Token => "token",
            RegexDeclKind::Rule => "rule",
            RegexDeclKind::Regex => "regex",
        }),
        Stmt::RuleDecl { is_our: true, .. } => Some("rule"),
        _ => None,
    }
}

impl<'ast> Visit<'ast> for OurScoped {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        self.found = our_scoped_kind(stmt);
        let own_package = matches!(
            stmt,
            Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } | Stmt::Package { .. }
        );
        if self.found.is_none() && !own_package {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_none() {
            walk_expr(self, expr);
        }
    }
}
