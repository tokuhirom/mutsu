//! A type declared twice: `enum E <a>; enum E <b>`.
//!
//! A `my` type is a name of its scope only. Any other type is installed in the
//! package around it, wherever its declaration stands, so a second one of that
//! name is `X::Redeclaration` even from another block or routine. A stub
//! (`class A { ... }`) is completed by a declaration of its kind, roles of one
//! name are the variants of one role, and a plain `package` may be opened
//! again.

use super::{Ctx, ScopeDiagnostic};
use crate::ast::{Expr, PackageKind, Stmt};
use std::collections::HashMap;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Kind {
    Class,
    Module,
    Role,
    Enum,
    Subset,
    /// A value of an enum. A later type may not take its name; a value may
    /// have the name of anything.
    EnumValue,
}

/// A type declaration seen.
#[derive(Debug, Clone, Copy)]
pub(super) struct DeclaredType {
    kind: Kind,
    stub: bool,
    /// The declaration's id: the walk can meet a copy of a declaration.
    site: u64,
}

impl DeclaredType {
    /// Whether `now` may take the name `self` has.
    // Cost: O(1).
    fn allows(&self, now: &Self) -> bool {
        (self.site != 0 && self.site == now.site)
            || now.kind == Kind::EnumValue
            || (self.kind == now.kind && (self.stub || now.kind == Kind::Role))
    }
}

/// The types installed in packages so far, and the package the walk is in.
#[derive(Default)]
pub(super) struct PackageTypes {
    /// The qualified name of the current package, empty for `GLOBAL`.
    package: String,
    installed: HashMap<String, DeclaredType>,
}

/// Records `now` under `name`, unless an earlier declaration keeps it. Answers
/// whether the earlier one refuses it.
// Cost: O(|name|).
fn install(types: &mut HashMap<String, DeclaredType>, name: String, now: DeclaredType) -> bool {
    match types.get(&name) {
        Some(earlier) if !earlier.allows(&now) => return true,
        Some(_) if now.kind == Kind::EnumValue => return false,
        _ => {}
    }
    types.insert(name, now);
    false
}

/// Whether `body` is a stub's (`{ ... }`).
// Cost: O(b), b = the statements of `body`.
fn is_stub(body: &[Stmt]) -> bool {
    body.iter().any(|stmt| {
        matches!(stmt, Stmt::Expr(Expr::Call { name, .. })
            if crate::ast::stub::is_marker(name.as_str()))
    })
}

impl Ctx {
    /// Checks the type `stmt` declares against the types of its scope and its
    /// package, and records it.
    // Cost: O(l + b), l = length of the declared names, b = the body's
    // statements.
    pub(super) fn check_redeclared_type(&mut self, stmt: &Stmt) {
        self.note_own_package(stmt);
        let (name, kind, lexical, stub, site) = match stmt {
            Stmt::ClassDecl {
                name,
                name_expr: None,
                is_lexical,
                body,
                marks,
                decl_id,
                ..
            } if !marks.anon => (name, Kind::Class, *is_lexical, is_stub(body), *decl_id),
            Stmt::RoleDecl {
                name,
                is_lexical,
                body,
                marks,
                decl_id,
                ..
            } if !marks.anon => (name, Kind::Role, *is_lexical, is_stub(body), *decl_id),
            Stmt::Package {
                name,
                kind: PackageKind::Module,
                is_my,
                body,
                decl_id,
                ..
            } => (name, Kind::Module, *is_my, is_stub(body), *decl_id),
            Stmt::EnumDecl {
                name,
                is_my,
                decl_id,
                ..
            } => (name, Kind::Enum, *is_my, false, *decl_id),
            Stmt::SubsetDecl {
                name,
                is_my,
                decl_id,
                ..
            } => (name, Kind::Subset, *is_my, false, *decl_id),
            _ => return,
        };
        if self.repeats_declaration {
            return;
        }
        let written = name.as_str();
        if !written.is_empty() && !written.starts_with("__") {
            let now = DeclaredType { kind, stub, site };
            if self.type_name_taken(written, now, lexical) && self.found.is_none() {
                self.found = Some(ScopeDiagnostic::RedeclaredSymbol(
                    written.to_string(),
                    self.line,
                ));
            }
        }
        if let Stmt::EnumDecl { variants, .. } = stmt {
            let now = DeclaredType {
                kind: Kind::EnumValue,
                stub: false,
                site: 0,
            };
            for (value, _) in variants.iter().filter(|(v, _)| !v.starts_with("__")) {
                self.type_name_taken(value, now, lexical);
            }
        }
    }

    /// Records the declaration `now` of `name`, and answers whether the name
    /// is taken.
    // Cost: O(|name|).
    fn type_name_taken(&mut self, name: &str, now: DeclaredType, lexical: bool) -> bool {
        let scope = self
            .scopes
            .iter_mut()
            .rev()
            .find(|s| s.kind != super::ScopeKind::Header);
        let in_scope = scope.is_some_and(|s| install(&mut s.types, name.to_string(), now));
        if lexical {
            return in_scope;
        }
        let qualified = match self.in_lexical_package(name) {
            Some(own) => own,
            None => qualify(&self.package_types.package, name),
        };
        install(&mut self.package_types.installed, qualified, now) || in_scope
    }

    /// `G::A` where a lexical package `G` is in scope: `A` is installed in that
    /// one, which another block's `my grammar G` is not.
    // Cost: O(d + |name|), d = lexical scope depth.
    fn in_lexical_package(&self, name: &str) -> Option<String> {
        let (head, _) = name.split_once("::")?;
        let scope = self
            .scopes
            .iter()
            .rev()
            .find(|scope| scope.own_packages.contains(head))?;
        Some(format!("\u{0}{}::{name}", scope.id))
    }

    /// Records the package `stmt` declares when it is a name of its scope only.
    // Cost: O(l), l = length of its name.
    fn note_own_package(&mut self, stmt: &Stmt) {
        let name = match stmt {
            Stmt::ClassDecl {
                name,
                name_expr: None,
                is_lexical: true,
                ..
            }
            | Stmt::RoleDecl {
                name,
                is_lexical: true,
                ..
            }
            | Stmt::Package {
                name, is_my: true, ..
            } => name,
            _ => return,
        };
        if let Some(scope) = self
            .scopes
            .iter_mut()
            .rev()
            .find(|s| s.kind != super::ScopeKind::Header)
        {
            scope.own_packages.insert(name.to_string());
        }
    }

    /// Runs `f` in the package that `stmt` declares. A `unit` one stays the
    /// current package. A package that others of its name can stand beside (a
    /// lexical, an anonymous one, a role) is told apart from them.
    // Cost: O(l + t), l = length of the package's qualified name, t = the types
    // of the scope for a `unit` one, plus `f`.
    pub(super) fn in_package(&mut self, stmt: &mut Stmt, f: impl FnOnce(&mut Self, &mut Stmt)) {
        let (name, own, unit) = match stmt {
            Stmt::ClassDecl {
                name,
                name_expr,
                is_lexical,
                is_unit,
                marks,
                ..
            } => (
                *name,
                *is_lexical || marks.anon || name_expr.is_some(),
                *is_unit,
            ),
            Stmt::RoleDecl { name, .. } => (*name, true, false),
            Stmt::Package {
                name,
                is_my,
                is_unit,
                ..
            } => (*name, *is_my, *is_unit),
            _ => return f(self, stmt),
        };
        let mut inside = qualify(&self.package_types.package, name.as_str());
        if own {
            inside.push_str(&format!("\u{0}{}", self.next_scope_id));
        }
        let outside = std::mem::replace(&mut self.package_types.package, inside);
        if unit
            && let Some(scope) = self
                .scopes
                .iter_mut()
                .rev()
                .find(|s| s.kind != super::ScopeKind::Header)
        {
            // The rest of the file is the body of the package: a scope of its
            // own, where the package's name and the types ahead of it are free.
            scope.types.clear();
        }
        f(self, stmt);
        if !unit {
            self.package_types.package = outside;
        }
    }
}

/// `name` as a name of `package`.
// Cost: O(l), l = length of the two.
fn qualify(package: &str, name: &str) -> String {
    match name.strip_prefix("GLOBAL::") {
        Some(absolute) => absolute.to_string(),
        None if package.is_empty() => name.to_string(),
        None => format!("{package}::{name}"),
    }
}
