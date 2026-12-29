//! Package bindings used by the redeclaration check (#24254).
use super::super::{ScopeKind, redeclared::Declared};
use super::{Ctx, ScopeDiagnostic, qualify, without_marks};
use crate::ast::{PackageKind, Stmt};

impl Ctx {
    /// Whether the innermost scope has the package `name`: one that is no
    /// type, or that a qualified name is in.
    // Cost: O(1) expected.
    pub(in super::super) fn has_package(&self, name: &str) -> bool {
        self.own_scope().is_some_and(|s| s.packages.contains(name))
    }

    /// Checks the package `stmt` declares that is no type, or that the
    /// qualified name of its type is in, against the terms and the types of
    /// that name, and records it.
    // Cost: O(l), l = length of its name.
    pub(super) fn check_redeclared_package(&mut self, stmt: &Stmt) {
        let (name, plain, lexical) = match stmt {
            // What follows it is in a scope of its own.
            Stmt::Package { is_unit: true, .. } => {
                if let Some(scope) = self.scopes.last_mut() {
                    scope.after_unit_package = true;
                    scope.first_statement = None;
                }
                return;
            }
            Stmt::Package {
                name, kind, is_my, ..
            } => (name, *kind == PackageKind::Package, *is_my),
            Stmt::ClassDecl {
                name,
                name_expr: None,
                marks,
                ..
            }
            | Stmt::RoleDecl { name, marks, .. }
                if !marks.anon =>
            {
                (name, false, true)
            }
            Stmt::EnumDecl { name, .. } | Stmt::SubsetDecl { name, .. } => (name, false, true),
            _ => return,
        };
        let written = name.as_str().trim_start_matches("::");
        let (head, qualified) = match written.split_once("::") {
            Some((head, _)) => (head, true),
            None if plain => (written, false),
            None => return,
        };
        if self.repeats_declaration
            || head.is_empty()
            || head.starts_with("__")
            || crate::ast::core_named_type::is_core_type_name(head)
        {
            return;
        }
        let term = format!("\\{head}");
        let refused = self.own_scope().is_some_and(|scope| {
            let shared = scope.constant_terms.contains(head)
                || scope.symbols.get(term.as_str()) == Some(&Declared::Implied);
            self.has_lexical_term(head) && !(qualified && shared)
        });
        if refused {
            self.refuse_term_and_type(head);
        }
        if plain && !lexical && !qualified {
            let full = qualify(&self.package_types.package, head);
            self.package_types.heads.insert(full);
        }
        let types = &self.package_types;
        let full = qualify(&types.package, written);
        let is_type = plain && !lexical && types.installed.get(&full).is_some_and(|t| !t.stub);
        if is_type && self.found.is_none() {
            let found = ScopeDiagnostic::RedeclaredSymbol(without_marks(&full), self.line, None);
            self.found = Some(found);
        }
        let mut scopes = self.scopes.iter_mut().rev();
        if let Some(scope) = scopes.find(|s| s.kind != ScopeKind::Header) {
            scope.packages.insert(head.to_string());
        }
    }

    /// A compound declaration installs its last component under the visible
    /// head, even when its type object's name includes the current package.
    /// Only a missing head creates a new package here. Search the packages
    /// actually enclosing the declaration: A::B need not be inside A.
    // Cost: O((d + 1) * l), d = scope depth, l = qualified name length.
    pub(super) fn installation_key(&mut self, name: &str) -> String {
        let types = &self.package_types;
        let Some((head, _)) = name.split_once("::") else {
            return qualify(&types.package, name);
        };
        if head == "GLOBAL" {
            return qualify("", name);
        }
        if let Some(own) = self.in_lexical_package(name) {
            return own;
        }
        for package in std::iter::once(&types.package).chain(types.enclosing.iter().rev()) {
            let key = qualify(package, head);
            if types.heads.contains(&key) || types.installed.contains_key(&key) {
                let full = qualify(package, name);
                // An enclosing declaration is still being composed. A
                // same-named nested class can take over its written binding
                // (class A::B { class A::B {} }), unlike a finished sibling.
                if full == types.package || types.enclosing.contains(&full) {
                    return qualify(&types.package, name);
                }
                return full;
            }
        }
        let key = qualify(&types.package, head);
        let full = qualify(&types.package, name);
        self.package_types.heads.insert(key);
        full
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
    pub(super) fn note_own_package(&mut self, stmt: &Stmt) {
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
            .find(|s| s.kind != ScopeKind::Header)
        {
            scope.own_packages.insert(name.to_string());
        }
    }

    /// Runs `f` in the package that `stmt` declares. A `unit` one stays the
    /// current package. A package that others of its name can stand beside (a
    /// lexical, an anonymous one, a role) is told apart from them.
    // Cost: O((d + 1) * l + t), d = scope depth, l = length of the package's qualified name, t = the types
    // of the scope for a `unit` one, plus `f`.
    pub(in super::super) fn in_package(
        &mut self,
        stmt: &mut Stmt,
        f: impl FnOnce(&mut Self, &mut Stmt),
    ) {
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
        let mut inside = if own {
            qualify(&self.package_types.package, name.as_str())
        } else {
            self.installation_key(name.as_str())
        };
        if own {
            inside.push_str(&format!("\u{0}{}", self.next_scope_id));
        }
        let outside = std::mem::replace(&mut self.package_types.package, inside);
        self.package_types.enclosing.push(outside);
        if unit
            && let Some(scope) = self
                .scopes
                .iter_mut()
                .rev()
                .find(|s| s.kind != ScopeKind::Header)
        {
            // The rest of the file is the body of the package: a scope of its
            // own, where the package's name and the types ahead of it are free.
            scope.types.clear();
            scope.imported.clear();
        }
        f(self, stmt);
        if !unit && let Some(outside) = self.package_types.enclosing.pop() {
            self.package_types.package = outside;
        }
    }
}
