//! What an `import M` brings in when the unit itself declares `M` (#24122).
//! Such a module's exports are its `is export` declarations, so the import
//! hides no undeclared name -- unless the module fills its `EXPORT` stash by
//! hand, which only running it can tell.

use crate::ast::Stmt;
use crate::ast_visit::{Visit, walk_stmt, walk_stmts};
use crate::symbol::Symbol;

/// The compiler's own call that exports a type; it names no `EXPORT` stash.
pub(crate) const EXPORT_TYPE_CALL: &str = "__MUTSU_EXPORT_TYPE__";

/// Whether every name `import module` brings into the unit `stmts` is one of
/// the unit's own `is export` declarations.
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn exports_are_known(stmts: &[Stmt], module: &str) -> bool {
    let mut search = PackageSearch {
        path: None,
        wanted: module,
        found: false,
    };
    walk_stmts(&mut search, stmts);
    search.found && !mentions_export_stash(stmts)
}

/// Whether the unit spells `EXPORT` anywhere: a `sub EXPORT`, an `EXPORT::`
/// package, a stash read by name.
// Cost: O(n), n = size of the unit's AST.
fn mentions_export_stash(stmts: &[Stmt]) -> bool {
    let printed = format!("{stmts:?}");
    printed.matches("EXPORT").count() != printed.matches(EXPORT_TYPE_CALL).count()
}

/// Whether [`exports_are_known`] holds for every `import` of the unit.
// Cost: O(n * i), n = size of the unit's AST, i = its `import`s.
pub(super) fn every_import_is_known(stmts: &[Stmt]) -> bool {
    let mut imports = Imports::default();
    walk_stmts(&mut imports, stmts);
    imports
        .modules
        .iter()
        .all(|module| exports_are_known(stmts, module))
}

#[derive(Default)]
struct Imports {
    modules: Vec<String>,
}

impl<'ast> Visit<'ast> for Imports {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Import { module, .. } = stmt {
            self.modules.push(module.clone());
        }
        walk_stmt(self, stmt);
    }
}

/// The names an `import` brings in.
#[derive(Default)]
pub(super) struct Imported {
    /// The `constant`s and enum keys.
    pub(super) terms: Vec<String>,
    /// The subs, and the methods exported as subs.
    pub(super) routines: Vec<String>,
}

/// What `import module :tags` brings in.
// Cost: O(n), n = size of the unit's AST.
pub(super) fn imported_names(stmts: &[Stmt], module: &str, tags: &[String]) -> Imported {
    let mut names = ExportedNames {
        path: None,
        wanted: module,
        inside: false,
        tags,
        found: Imported::default(),
    };
    walk_stmts(&mut names, stmts);
    names.found
}

/// The package `stmt` declares, if it is one.
// Cost: O(1).
fn declared_package(stmt: &Stmt) -> Option<Symbol> {
    match stmt {
        Stmt::Package { name, .. }
        | Stmt::ClassDecl { name, .. }
        | Stmt::RoleDecl { name, .. } => Some(*name),
        _ => None,
    }
}

/// `name` declared in the package `path`, fully qualified.
// Cost: O(1) expected, one memo probe.
fn declared_in(path: Option<Symbol>, name: Symbol) -> Symbol {
    match path {
        Some(path) => crate::qualified::qualified(path, name),
        None => name,
    }
}

/// Whether `import wanted` means the package `name`, in full `path_name`. A
/// sibling's short name does too.
// Cost: O(|wanted|).
fn is_named(wanted: &str, path_name: Symbol, name: Symbol) -> bool {
    path_name.as_str() == wanted || name.as_str() == wanted
}

struct PackageSearch<'a> {
    path: Option<Symbol>,
    wanted: &'a str,
    found: bool,
}

impl<'ast> Visit<'ast> for PackageSearch<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        let Some(name) = declared_package(stmt) else {
            return walk_stmt(self, stmt);
        };
        let inner = declared_in(self.path, name);
        self.found = is_named(self.wanted, inner, name);
        let outer = self.path.replace(inner);
        walk_stmt(self, stmt);
        self.path = outer;
    }
}

struct ExportedNames<'a> {
    path: Option<Symbol>,
    wanted: &'a str,
    /// The walk is in the wanted package.
    inside: bool,
    tags: &'a [String],
    found: Imported,
}

impl ExportedNames<'_> {
    /// Whether the import takes a declaration exported under `exported`.
    // Cost: O(e * t), e = its tags, t = the import's.
    fn takes(&self, exported: &[String]) -> bool {
        let default = |tag: &String| tag == "DEFAULT";
        exported.iter().any(|tag| tag == "MANDATORY")
            || if self.tags.is_empty() {
                exported.is_empty() || exported.iter().any(default)
            } else {
                self.tags.iter().any(|tag| {
                    tag == "ALL" || exported.contains(tag) || exported.is_empty() && default(tag)
                })
            }
    }
}

impl<'ast> Visit<'ast> for ExportedNames<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Some(name) = declared_package(stmt) {
            let inner = declared_in(self.path, name);
            let was_inside = self.inside;
            self.inside |= is_named(self.wanted, inner, name);
            let outer = self.path.replace(inner);
            walk_stmt(self, stmt);
            self.path = outer;
            self.inside = was_inside;
            return;
        }
        if self.inside {
            match stmt {
                Stmt::VarDecl {
                    name,
                    is_export: true,
                    export_tags,
                    ..
                } if self.takes(export_tags) => {
                    self.found.terms.push(name.clone());
                }
                Stmt::SubDecl {
                    name,
                    is_export: true,
                    export_tags,
                    ..
                }
                | Stmt::ProtoDecl {
                    name,
                    is_export: true,
                    export_tags,
                    ..
                }
                | Stmt::MethodDecl {
                    name,
                    is_export: true,
                    export_tags,
                    ..
                } if self.takes(export_tags) => {
                    self.found.routines.push(name.resolve());
                }
                Stmt::EnumDecl {
                    variants,
                    is_export: true,
                    export_tags,
                    ..
                } if self.takes(export_tags) => {
                    self.found.terms.extend(crate::parser::enum_value_names(variants));
                }
                _ => {}
            }
        }
        walk_stmt(self, stmt);
    }
}
