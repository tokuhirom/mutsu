//! Which packages' bodies declare the types of a unit (#24174). A type declared
//! in a package's body is known by its short name in that body only: outside
//! it, `module M { class O { } }; say O` names nothing, however the
//! scope-blind declaration set (`scope_blind_declared_names`) answers.

use crate::ast::Stmt;
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_param, walk_stmt, walk_stmts};
use crate::symbol::Symbol;
use std::collections::{HashMap, HashSet};

/// The types a unit declares in the bodies of its packages.
#[derive(Default)]
pub(super) struct PackageTypes {
    /// By package name as declared, the types its body declares (a nested
    /// package's own are that one's). Packages of one name share an entry.
    bodies: HashMap<Symbol, HashSet<Symbol>>,
    /// The names something else of the unit declares too, or an `import` of
    /// the unit may bring in: these are never hidden.
    elsewhere: HashSet<Symbol>,
    /// The types declared `is export`.
    exported: Vec<Symbol>,
    /// The unit has an `import`.
    imports: bool,
    /// The packages the walk is in, outermost first.
    open: Vec<Symbol>,
    /// The type being walked, whose name the visitor reports as a plain
    /// `Decl` after its statement was recorded.
    recorded: Option<Symbol>,
    /// The unit imports names the walk cannot see, any of which may be the
    /// name of a package's type.
    unseen_imports: bool,
}

/// The package whose body `stmt` holds, if it does.
// Cost: O(1).
pub(super) fn package_with_body(stmt: &Stmt) -> Option<Symbol> {
    match stmt {
        Stmt::Package { name, .. }
        | Stmt::ClassDecl { name, .. }
        | Stmt::RoleDecl { name, .. }
        | Stmt::AugmentClass { name, .. }
        | Stmt::PackageRuntimeBody { name, .. } => Some(*name),
        _ => None,
    }
}

impl PackageTypes {
    // Cost: O(n), n = size of the unit's AST.
    pub(super) fn of_unit(stmts: &[Stmt]) -> Self {
        let mut types = Self::default();
        walk_stmts(&mut types, stmts);
        if types.imports {
            types.elsewhere.extend(types.exported.drain(..));
        }
        types
    }

    /// Whether the unit declares `name` in packages' bodies only, none of
    /// which is one of `open`.
    // Cost: O(p), p = the unit's packages that declare types.
    pub(super) fn hides(&self, name: &str, open: &[Symbol]) -> bool {
        if self.unseen_imports || self.bodies.is_empty() {
            return false;
        }
        let Some(name) = Symbol::lookup(name) else {
            return false;
        };
        let declares = |package: &Symbol| {
            self.bodies.get(package).is_some_and(|types| types.contains(&name))
        };
        !self.elsewhere.contains(&name)
            && self.bodies.values().any(|types| types.contains(&name))
            && !open.iter().any(declares)
    }

    /// Record a type declared at the walk's position. `class A::B` declares
    /// the package `A` as well.
    // Cost: O(s), s = segments of `name`.
    fn record(&mut self, name: Symbol) {
        for declared in crate::qualified::package_ancestors(name) {
            match self.open.last() {
                Some(package) => self.bodies.entry(*package).or_default().insert(declared),
                None => self.elsewhere.insert(declared),
            };
        }
        self.recorded = Some(name);
    }
}

impl<'ast> Visit<'ast> for PackageTypes {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::Use { module, .. } => {
                self.unseen_imports |= super::undeclared_names::use_imports_terms(module);
            }
            Stmt::Import { .. } => self.imports = true,
            Stmt::Need { .. } => self.unseen_imports = true,
            Stmt::ClassDecl { name, .. }
            | Stmt::RoleDecl { name, .. }
            | Stmt::Package { name, .. }
            | Stmt::SubsetDecl { name, .. }
            | Stmt::EnumDecl { name, .. } => self.record(*name),
            _ => {}
        }
        match stmt {
            Stmt::ClassDecl { name, export_tags: Some(_), .. }
            | Stmt::RoleDecl { name, is_export: true, .. }
            | Stmt::SubsetDecl { name, is_export: true, .. }
            | Stmt::EnumDecl { name, is_export: true, .. } => self.exported.push(*name),
            _ => {}
        }
        let package = package_with_body(stmt);
        self.open.extend(package);
        walk_stmt(self, stmt);
        if package.is_some() {
            self.open.pop();
        }
        self.recorded = None;
    }

    fn visit_expr(&mut self, expr: &'ast crate::ast::Expr) {
        if let crate::ast::Expr::Call { name, args, .. } = expr
            && name.as_str() == super::undeclared_routines::unit_exports::EXPORT_TYPE_CALL
        {
            for arg in args {
                if let crate::ast::Expr::Literal(value) = arg {
                    self.exported.push(Symbol::intern(&value.to_string_value()));
                }
            }
        }
        walk_expr(self, expr);
    }

    fn visit_param(&mut self, param: &'ast crate::ast::ParamDef) {
        // `::T` declares a type for the rest of its scope.
        if let Some(capture) = &param.type_capture {
            self.elsewhere.insert(Symbol::intern(capture));
        }
        walk_param(self, param);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            NameKind::Decl if self.recorded.is_some_and(|recorded| recorded.as_str() == name) => {
                self.recorded = None;
            }
            NameKind::Decl
            | NameKind::SubDecl
            | NameKind::VarDecl
            | NameKind::AssignTarget
            | NameKind::Param
            | NameKind::BlockParam
            | NameKind::Label => {
                self.elsewhere
                    .insert(Symbol::intern(super::undeclared_routines::bare_name(name)));
            }
            _ => {}
        }
    }
}
