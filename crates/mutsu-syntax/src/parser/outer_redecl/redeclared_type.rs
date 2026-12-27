//! A type declared twice: `enum E <a>; enum E <b>`.
//!
//! A `my` type is a name of its scope only. Any other type is installed in the
//! package around it, wherever its declaration stands, so a second one of that
//! name is `X::Redeclaration` even from another block or routine. A stub
//! (`class A { ... }`) is completed by a declaration of its kind, roles of one
//! name are the variants of one role, and a plain `package` may be opened
//! again.

use super::numeric_lineage::NumericKind;
use super::{Ctx, ScopeDiagnostic};
use crate::ast::{Expr, PackageKind, Stmt};
use crate::symbol::Symbol;
use std::collections::HashMap;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Kind {
    Class,
    Module,
    Role,
    Enum,
    Subset,
    /// A value of an enum. A later type may not take its name; a value may
    /// have the name of anything but a label.
    EnumValue,
    /// A label, `FOO:`, which has its name for itself.
    Label,
}

/// A type declaration seen.
#[derive(Debug, Clone, Copy)]
pub(super) struct DeclaredType {
    kind: Kind,
    stub: bool,
    /// A class without a parent and without a role.
    plain: bool,
    /// The declaration's id: the walk can meet a copy of a declaration.
    site: u64,
    /// The numeric type it is, with its written name. A value of an enum has
    /// that of the enum.
    numeric: Option<(NumericKind, Symbol)>,
}

impl DeclaredType {
    /// What numeric type it is, if it is one, with the name it was given.
    // Cost: O(1).
    pub(super) fn numeric(&self) -> Option<(NumericKind, Symbol)> {
        self.numeric.filter(|_| !self.stub)
    }

    /// Whether it is a class with no ancestor but `Any` and `Mu`.
    // Cost: O(1).
    pub(super) fn is_plain_class(&self) -> bool {
        self.kind == Kind::Class && self.plain && !self.stub
    }

    /// Whether only its own values and those of its descendants fit it.
    // Cost: O(1).
    pub(super) fn is_nominal(&self) -> bool {
        matches!(self.kind, Kind::Class | Kind::Role | Kind::Enum) && !self.stub
    }

    /// Whether it is a role.
    // Cost: O(1).
    pub(super) fn is_role(&self) -> bool {
        self.kind == Kind::Role
    }

    /// Whether its body is still to come.
    // Cost: O(1).
    pub(super) fn is_stub(&self) -> bool {
        self.stub
    }

    /// Whether `now` may take the name `self` has.
    // Cost: O(1).
    fn allows(&self, now: &Self) -> bool {
        (self.site != 0 && self.site == now.site)
            || (now.kind == Kind::EnumValue && self.kind != Kind::Label)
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

/// Marks the `site` of a label, which is a place in the source and no
/// declaration's id.
const LABEL_SITE: u64 = 1 << 63;

/// The label written before `stmt`.
// Cost: O(1).
fn label_of(stmt: &Stmt) -> Option<&str> {
    use crate::ast::parsed::ParsedStmt;
    match stmt {
        Stmt::Label { name, .. } => Some(name),
        Stmt::For { label, .. }
        | Stmt::While { label, .. }
        | Stmt::Loop { label, .. }
        | Stmt::Expr(Expr::DoBlock { label, .. }) => label.as_deref(),
        Stmt::Expr(Expr::Spelled(spelled)) => match &spelled.expr {
            Expr::DoBlock { label, .. } => label.as_deref(),
            _ => None,
        },
        Stmt::Expr(Expr::DoStmt(stmt)) => match stmt.as_ref() {
            Stmt::For { label, .. } => label.as_deref(),
            _ => None,
        },
        Stmt::Ast(node) => match node.as_ref() {
            ParsedStmt::WhileLoop(w) => w.label.as_deref(),
            ParsedStmt::Loop(l) => l.label.as_deref(),
            _ => None,
        },
        _ => None,
    }
}

/// Whether `body` is a stub role's (`{ ... }`).
// Cost: O(b), b = the statements of `body`.
fn is_stub(body: &[Stmt]) -> bool {
    body.iter().any(|stmt| {
        matches!(stmt, Stmt::Expr(Expr::Call { name, .. })
            if crate::ast::stub::is_marker(name.as_str()))
    })
}

/// Whether `stmt` is a class that names no parent, role or trait.
// Cost: O(1).
fn has_no_ancestor(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::ClassDecl { parents, hidden_parents, does_parents, custom_traits, .. }
        if parents.is_empty()
            && hidden_parents.is_empty()
            && does_parents.is_empty()
            && custom_traits.is_empty())
}

impl Ctx {
    /// Whether the walk is in no package.
    // Cost: O(1).
    pub(super) fn in_no_package(&self) -> bool {
        self.package_types.package.is_empty()
    }

    /// The type `name` that the unit declared ahead of this place, with its
    /// full name.
    // Cost: O(d + p * l), d = lexical scope depth, p = nesting of the package,
    // l = length of the names.
    pub(super) fn visible_type(&self, name: &str) -> Option<(DeclaredType, String)> {
        let types = &self.package_types;
        let lexical = self.scopes.iter().rev().find_map(|s| s.types.get(name));
        if lexical.is_none() && !name.contains("::") {
            return None;
        }
        let mut package = types.package.as_str();
        let installed = loop {
            let full = qualify(package, name);
            if let Some(found) = types.installed.get(&full) {
                break Some((*found, without_marks(&full)));
            }
            if package.is_empty() {
                break None;
            }
            package = package.rsplit_once("::").map_or("", |(outer, _)| outer);
        };
        match (lexical, installed) {
            (Some(own), Some((found, full))) if own.site == found.site => Some((*own, full)),
            (Some(own), _) => Some((*own, name.to_string())),
            (None, installed) => installed,
        }
    }

    /// Checks the type `stmt` declares against the types of its scope and its
    /// package, and records it.
    // Cost: O(l + b), l = length of the declared names, b = the body's
    // statements.
    pub(super) fn check_redeclared_type(&mut self, stmt: &Stmt) {
        self.note_own_package(stmt);
        self.check_redeclared_package(stmt);
        let (name, kind, lexical, stub, site) = match stmt {
            Stmt::ClassDecl {
                name,
                name_expr: None,
                is_lexical,
                body,
                marks,
                decl_id,
                ..
            } if !marks.anon => {
                let stub = crate::ast::stub::is_stub_package_body(body);
                (name, Kind::Class, *is_lexical, stub, *decl_id)
            }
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
            } => {
                let stub = crate::ast::stub::is_stub_package_body(body);
                (name, Kind::Module, *is_my, stub, *decl_id)
            }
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
        let numeric = self.declared_numeric(stmt);
        let written = name.as_str();
        if !written.is_empty() && !written.starts_with("__") {
            let now = DeclaredType {
                kind,
                stub,
                plain: has_no_ancestor(stmt),
                site,
                numeric,
            };
            if self.has_lexical_term(written) {
                self.refuse_term_and_type(written);
            }
            let imported = self.is_imported_type(written, &now);
            if (self.type_name_taken(written, now, lexical) || imported) && self.found.is_none() {
                self.found = Some(ScopeDiagnostic::RedeclaredSymbol(
                    written.to_string(),
                    self.line,
                    None,
                ));
            }
        }
        if let Stmt::EnumDecl { variants, .. } = stmt {
            self.check_enum_values(variants, site);
            let now = DeclaredType {
                kind: Kind::EnumValue,
                stub: false,
                plain: false,
                site,
                numeric,
            };
            for (value, _) in variants.iter().filter(|(v, _)| !v.starts_with("__")) {
                self.type_name_taken(value, now, lexical);
            }
        }
    }

    /// Checks the label of `stmt`, a name of its scope, and records it.
    // Cost: O(s), s = length of the statement; O(1) without a label.
    pub(super) fn check_redeclared_label(&mut self, stmt: &Stmt) {
        let Some(name) = label_of(stmt) else {
            return;
        };
        if self.repeats_declaration {
            return;
        }
        let from = self.place_in_statement(name);
        let now = DeclaredType {
            kind: Kind::Label,
            stub: false,
            plain: false,
            // Copies of a statement stand in one place.
            site: LABEL_SITE | u64::from(from.unwrap_or(self.statement.from)),
            numeric: None,
        };
        let scope = self
            .scopes
            .iter_mut()
            .rev()
            .find(|s| s.kind != super::ScopeKind::Header);
        let taken = scope.is_some_and(|scope| {
            let term = scope.symbols.contains_key(format!("\\{name}").as_str());
            install(&mut scope.types, name.to_string(), now) || term
        });
        if self.has_package(name) || self.imported_name(name).is_some() {
            self.refuse_term_and_type(name);
        }
        if taken && self.found.is_none() {
            let at = from.map(|from| from + name.len() as u32 + 1);
            self.found = Some(ScopeDiagnostic::RedeclaredSymbol(
                name.to_string(),
                self.line_of(at),
                at,
            ));
        }
    }

    /// Whether the innermost scope has the value `name` of an enum, or a label
    /// of that name.
    // Cost: O(1) expected.
    pub(super) fn has_fixed_name(&self, name: &str, types: bool) -> bool {
        let scope = self
            .scopes
            .iter()
            .rev()
            .find(|s| s.kind != super::ScopeKind::Header);
        scope
            .and_then(|scope| scope.types.get(name))
            .is_some_and(|declared| types || matches!(declared.kind, Kind::EnumValue | Kind::Label))
    }

    /// The innermost scope, but for the header of a `loop`.
    // Cost: O(1).
    pub(super) fn own_scope(&self) -> Option<&super::Scope> {
        let mut scopes = self.scopes.iter().rev();
        scopes.find(|s| s.kind != super::ScopeKind::Header)
    }

    /// [`Self::own_scope`], to declare in.
    // Cost: O(1).
    pub(super) fn own_scope_mut(&mut self) -> Option<&mut super::Scope> {
        let mut scopes = self.scopes.iter_mut().rev();
        scopes.find(|s| s.kind != super::ScopeKind::Header)
    }

    /// Whether the innermost scope has the package `name`: one that is no
    /// type, or that a qualified name is in.
    // Cost: O(1) expected.
    pub(super) fn has_package(&self, name: &str) -> bool {
        self.own_scope().is_some_and(|s| s.packages.contains(name))
    }

    /// Checks the package `stmt` declares that is no type, or that the
    /// qualified name of its type is in, against the terms and the types of
    /// that name, and records it.
    // Cost: O(l), l = length of its name.
    fn check_redeclared_package(&mut self, stmt: &Stmt) {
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
                || scope.symbols.get(term.as_str()) == Some(&super::redeclared::Declared::Implied);
            self.has_lexical_term(head) && !(qualified && shared)
        });
        if refused {
            self.refuse_term_and_type(head);
        }
        let types = &self.package_types;
        let full = qualify(&types.package, written);
        let is_type = plain && !lexical && types.installed.get(&full).is_some_and(|t| !t.stub);
        if is_type && self.found.is_none() {
            let found = ScopeDiagnostic::RedeclaredSymbol(without_marks(&full), self.line, None);
            self.found = Some(found);
        }
        let mut scopes = self.scopes.iter_mut().rev();
        if let Some(scope) = scopes.find(|s| s.kind != super::ScopeKind::Header) {
            scope.packages.insert(head.to_string());
        }
    }

    /// Whether the innermost scope declares the term `name`, which is no
    /// package's (`our \\x`).
    // Cost: O(1) expected.
    pub(super) fn has_lexical_term(&self, name: &str) -> bool {
        self.scopes
            .iter()
            .rev()
            .find(|s| s.kind != super::ScopeKind::Header)
            .is_some_and(|scope| {
                scope.symbols.contains_key(format!("\\{name}").as_str())
                    && !scope.package_terms.contains(name)
            })
    }

    /// Notes that the innermost scope declares `our \\NAME`.
    // Cost: O(|name|).
    pub(super) fn note_package_term(&mut self, name: &str) {
        let scope = self
            .scopes
            .iter_mut()
            .rev()
            .find(|s| s.kind != super::ScopeKind::Header);
        if let Some(scope) = scope {
            scope.package_terms.insert(name.to_string());
        }
    }

    /// Reports that a scope declares `name` both as a term and as a type,
    /// where rakudo does: at the start of the scope.
    // Cost: O(|name|).
    pub(super) fn refuse_term_and_type(&mut self, name: &str) {
        if self.found.is_some() {
            return;
        }
        let (line, at) = self.scope_start();
        self.found = Some(ScopeDiagnostic::RedeclaredSymbol(
            name.to_string(),
            line,
            at,
        ));
    }

    /// Checks the values of an enum, declared at `site`, against each other
    /// and against its scope: a name that a type or another enum has already
    /// is a worry, that of a constant an error.
    // Cost: O(l), l = length of the values' names.
    fn check_enum_values(&mut self, variants: &[(String, Option<Expr>)], site: u64) {
        let scope = self
            .scopes
            .iter()
            .rev()
            .find(|s| s.kind != super::ScopeKind::Header);
        let Some(scope) = scope else {
            return;
        };
        let mut seen = std::collections::HashSet::new();
        let mut taken: Vec<&str> = Vec::new();
        let mut constant = None;
        for (value, _) in variants.iter().filter(|(v, _)| !v.starts_with("__")) {
            let earlier = scope.types.get(value);
            if !seen.insert(value)
                || earlier.is_some_and(|t| t.site == 0 || t.site != site)
                || scope.packages.contains(value)
                || scope.imported.contains_key(value)
            {
                taken.push(value);
            }
            let labels = earlier.is_some_and(|t| t.kind == Kind::Label);
            if labels || scope.symbols.contains_key(format!("\\{value}").as_str()) {
                constant.get_or_insert(value);
            }
        }
        if let Some(name) = constant {
            if self.found.is_none() {
                self.found = Some(ScopeDiagnostic::RedeclaredSymbol(
                    name.clone(),
                    self.line,
                    None,
                ));
            }
        } else if !taken.is_empty() {
            let symbol = taken.join(" and ");
            let at = self.place_in_statement("enum");
            self.worries.push(super::RedeclarationWorry {
                symbol,
                line: self.line_of(at),
                at: at.unwrap_or(u32::MAX),
            });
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
            scope.imported.clear();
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

/// A qualified name without the marks that tell packages of one name apart.
// Cost: O(l), l = length of the name.
fn without_marks(name: &str) -> String {
    let parts = name.split("::");
    let plain = parts.map(|part| part.split_once('\u{0}').map_or(part, |(plain, _)| plain));
    plain
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>()
        .join("::")
}
