//! `$?MODULE`: the innermost `module` around the code, however deep in its
//! classes and packages the code is.
//!
//! `$?PACKAGE` is the package the compiler is in, but no compiler state tells
//! that one is a `module`. So each `$?MODULE` a unit writes inside a module is
//! replaced by the module's name before the unit is compiled. One outside any
//! module keeps its variable; an `EVAL` in a module has it answered from the
//! package it runs in.

use crate::ast::{Expr, Literal, PackageKind, Stmt};
use crate::ast_visit::{
    Visit, VisitMut, walk_expr, walk_expr_mut, walk_stmt, walk_stmt_mut, walk_stmts,
};
use crate::symbol::Symbol;

/// The name of the variable in the AST (`$?MODULE`, `::?MODULE`).
const NAME: &str = "?MODULE";

#[derive(Default)]
struct Finder {
    found: bool,
}

impl<'ast> Visit<'ast> for Finder {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Var(name) if name == NAME => self.found = true,
            _ if !self.found => walk_expr(self, expr),
            _ => {}
        }
    }
}

/// Whether `stmts` declares a module itself: most units declare none, and
/// need no search of their code.
// Cost: O(s), s = statements of the list.
fn declares_module(stmts: &[Stmt]) -> bool {
    stmts.iter().any(|stmt| {
        matches!(
            stmt,
            Stmt::Package {
                kind: PackageKind::Module,
                ..
            }
        )
    })
}

struct Resolver {
    /// The full name of the package the walk is in.
    package: Option<String>,
    /// The full name of the module around it.
    module: Option<Symbol>,
}

impl Resolver {
    /// The full name of a package `name` declared here, as
    /// `Compiler::qualify_package_name` gives it.
    // Cost: O(n), n = length of the name.
    fn qualified(&self, name: &str) -> String {
        match (&self.package, name.strip_prefix("GLOBAL::")) {
            (_, Some(absolute)) => absolute.to_string(),
            (Some(package), None) => format!("{package}::{name}"),
            (None, None) => name.to_string(),
        }
    }
}

impl VisitMut for Resolver {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        let (name, unit, module) = match &*stmt {
            Stmt::Package {
                name,
                kind,
                is_unit,
                is_my,
                decl_id,
                ..
            } => {
                let written = name.as_str();
                let mut full = self.qualified(written);
                // The storage name of a `my module`.
                if *is_my && *decl_id != 0 && !crate::qualified::is_qualified_str(written) {
                    full = format!("{full}\u{0}{decl_id}");
                }
                (full, *is_unit, matches!(kind, PackageKind::Module))
            }
            Stmt::ClassDecl { name, .. } | Stmt::RoleDecl { name, .. } => {
                (self.qualified(name.as_str()), false, false)
            }
            _ => return walk_stmt_mut(self, stmt),
        };
        let module = if module {
            Some(Symbol::intern(&name))
        } else {
            self.module
        };
        let outer = (self.package.replace(name), self.module);
        self.module = module;
        walk_stmt_mut(self, stmt);
        if !unit {
            (self.package, self.module) = outer;
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Some(module) = self.module
            && matches!(expr, Expr::Var(name) if name == NAME)
        {
            *expr = Expr::Literal(Literal::package(module));
            return;
        }
        walk_expr_mut(self, expr);
    }
}

/// Whether `stmts` writes `$?MODULE` and declares a module.
// Cost: O(n), n = size of the unit when it declares a module; O(s) otherwise,
// s = its top-level statements.
fn writes_module_variable(stmts: &[Stmt]) -> bool {
    if !declares_module(stmts) {
        return false;
    }
    let mut finder = Finder::default();
    for stmt in stmts {
        finder.visit_stmt(stmt);
    }
    finder.found
}

/// Replace the `$?MODULE`s of a unit that are inside one of its modules. The
/// BEGIN prologue does it for the unit it splits.
// Cost: as `writes_module_variable`.
pub fn resolve_module_variable(stmts: &mut [Stmt]) {
    if !writes_module_variable(stmts) {
        return;
    }
    let mut resolver = Resolver {
        package: None,
        module: None,
    };
    for stmt in stmts {
        resolver.visit_stmt_mut(stmt);
    }
}

/// [`resolve_module_variable`] on a copy, or `None` when nothing is to do.
// Cost: O(n), n = size of the unit; a copy of it when there is something.
pub(super) fn with_module_variable(stmts: &[Stmt]) -> Option<Vec<Stmt>> {
    writes_module_variable(stmts).then(|| {
        let mut resolved = stmts.to_vec();
        resolve_module_variable(&mut resolved);
        resolved
    })
}

/// The declarations around the code a [`ScopeVariables`] walk is in.
#[derive(Clone, Copy, Default)]
struct Around {
    module: bool,
    class: bool,
    role: bool,
}

impl Around {
    /// Every kind of declaration.
    // Cost: O(1).
    fn everything() -> Self {
        Self {
            module: true,
            class: true,
            role: true,
        }
    }
}

/// Whether the language has a compiler variable `name` (`?LINE`, without its
/// sigil) of `sigil`, wherever it is written.
// Cost: O(1).
fn is_compiler_variable(sigil: char, name: &str) -> bool {
    match sigil {
        '$' => matches!(
            name,
            "?FILE"
                | "?LINE"
                | "?PACKAGE"
                | "?MODULE"
                | "?CLASS"
                | "?ROLE"
                | "?DISTRIBUTION"
                | "?TABSTOP"
                | "?NL"
                | "?BITS"
                | "?LANG"
                | "?LANGUAGE-REVISION"
                | "?SOURCE"
                // Of the language, and not implemented by rakudo.
                | "?RAKU"
                | "?PERL"
                | "?VM"
                | "?DISTRO"
                | "?KERNEL"
        ),
        '%' => name == "?RESOURCES",
        '&' => matches!(name, "?ROUTINE" | "?BLOCK"),
        _ => false,
    }
}

/// Finds the first variable with a `?` twigil that the language does not have,
/// and the first `$?MODULE`, `$?CLASS` or `$?ROLE` that no declaration around
/// it gives a value.
struct ScopeVariables<'a> {
    around: Around,
    found: Option<String>,
    /// Whether a `use` in scope may bring in any variable: its module computes
    /// its exports (`sub EXPORT { Map.new: '$?NAME' => 1 }`).
    imports_unknown: bool,
    /// Whether the code around the unit has the variable (`?NAME`, `@?NAME`).
    is_outer: &'a dyn Fn(&str) -> bool,
}

impl ScopeVariables<'_> {
    /// Record the variable `name` of `sigil` unless it has a value here.
    // Cost: O(n), n = length of the name.
    fn judge(&mut self, sigil: char, name: &str) {
        let has_value = match name {
            NAME => self.around.module,
            "?CLASS" => self.around.class,
            "?ROLE" => self.around.role,
            // `$?` is Perl's, `$?MY::x` a lookup in a package.
            name => {
                name.len() < 2
                    || !name.starts_with('?')
                    || name.contains("::")
                    || is_compiler_variable(sigil, name)
                    || self.imports_unknown
                    || match sigil {
                        '$' => (self.is_outer)(name),
                        _ => (self.is_outer)(&format!("{sigil}{name}")),
                    }
            }
        };
        if !has_value {
            self.found = Some(format!("{sigil}{name}"));
        }
    }

    /// [`Self::judge`] of an assignment's target, a scalar without its sigil.
    // Cost: O(n), n = length of the name.
    fn judge_target(&mut self, name: &str) {
        match name.chars().next() {
            Some(sigil @ ('@' | '%' | '&')) => self.judge(sigil, &name[1..]),
            _ => self.judge('$', name),
        }
    }
}

impl<'ast> Visit<'ast> for ScopeVariables<'_> {
    /// What a `use` brings in ends with the statements it stands in.
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        let outer = self.imports_unknown;
        walk_stmts(self, body);
        self.imports_unknown = outer;
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        let mut around = self.around;
        let mut rest_of_scope = false;
        match stmt {
            Stmt::Package { kind, is_unit, .. } => {
                around.module |= matches!(kind, PackageKind::Module);
                rest_of_scope = *is_unit;
            }
            Stmt::ClassDecl { is_unit, .. } => {
                around.class = true;
                rest_of_scope = *is_unit;
            }
            Stmt::RoleDecl { .. } => {
                around.class = true;
                around.role = true;
            }
            Stmt::AugmentClass { .. } => around.class = true,
            // Package bodies the prologue rewrote: their variables are set.
            Stmt::PackageRuntimeBody { .. } => around = Around::everything(),
            // rakudo declares no `is export` variable with this twigil.
            Stmt::Use { module, .. } | Stmt::Import { module, .. } => {
                self.imports_unknown |= crate::parser::exports_unlisted_vars(module);
            }
            // The scalar is stored without its sigil.
            Stmt::Assign { name, .. } => self.judge_target(name),
            _ => {}
        }
        let outer = std::mem::replace(&mut self.around, around);
        walk_stmt(self, stmt);
        if !rest_of_scope {
            self.around = outer;
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_some() {
            return;
        }
        let (sigil, name) = match expr {
            Expr::Var(name) => ('$', name.as_str()),
            Expr::ArrayVar(name) => ('@', name.as_str()),
            Expr::HashVar(name) => ('%', name.as_str()),
            Expr::CodeVar(name) => ('&', name.as_str()),
            Expr::AssignExpr { name, .. } => {
                self.judge_target(name);
                return walk_expr(self, expr);
            }
            _ => return walk_expr(self, expr),
        };
        self.judge(sigil, name);
    }
}

/// The first compiler variable (`$?NAME`) of a unit that rakudo does not have
/// where it is written: a name the language does not know, and, unless the unit
/// runs `inside_package`, a `$?MODULE`, `$?CLASS` or `$?ROLE` with no module,
/// class or role around it.
/// `is_outer` says which other names the code around the unit has.
// Cost: O(n) and a question for each `?` name, n = size of the unit's AST.
pub fn undeclared_scope_variable(
    stmts: &[Stmt],
    inside_package: bool,
    is_outer: &dyn Fn(&str) -> bool,
) -> Option<String> {
    let around = if inside_package {
        Around::everything()
    } else {
        Around::default()
    };
    let mut scan = ScopeVariables {
        around,
        found: None,
        imports_unknown: false,
        is_outer,
    };
    for stmt in stmts {
        scan.visit_stmt(stmt);
    }
    scan.found
}
