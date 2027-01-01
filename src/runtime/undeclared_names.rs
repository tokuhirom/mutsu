//! Compile-time detection of undeclared bareword terms in the mainline.
//!
//! Rakudo resolves a bareword term at compile time: `say FooBarBaz.^name`
//! dies with `===SORRY!=== ... Undeclared routine:\n    FooBarBaz used at line 1`
//! before anything runs: it compiles the term as a call of a routine of that
//! name, so the report lists it with the unit's undeclared routines (#20060). Without this check the term reached `GetBareWord`
//! at run time, whose last resort is the name as a `Str`, so a typo'd type
//! name silently became a string (#9768).
//!
//! The judgement is the `EVAL` undeclared-name walk (`eval_name_scans`), with
//! the same scope-blind declaration set the undeclared-routine check uses, so
//! the two agree on what "declared" means. Like that check it is conservative
//! in the safe direction: a unit that imports names the walk cannot see
//! (any `use`/`need`/`import`/`require` other than a pragma or `Test`, a
//! dynamically named sub) is not judged at all.

use super::eval_type_scans::{TypeArgs, scan};
use super::undeclared_routines::unit_exports::exports_are_known;
use super::undeclared_routines::{module_imports_no_names, scope_blind_declared_names};
use super::*;
use crate::ast::PhaserKind;
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt, walk_stmts};

/// Whether the unit declares a sub or class under a name only its run-time value
/// knows (`class ::($name) { }`): any bareword may then be that name.
#[derive(Default)]
pub(super) struct DynamicDeclaration {
    pub(super) found: bool,
}

impl<'ast> Visit<'ast> for DynamicDeclaration {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        match stmt {
            Stmt::SubDecl {
                name_expr: Some(_), ..
            }
            | Stmt::ClassDecl {
                name_expr: Some(_), ..
            } => self.found = true,
            _ => walk_stmt(self, stmt),
        }
    }
}

/// Whether a `use` of `module` may import a bareword term.
// Cost: O(1).
pub(super) fn use_imports_terms(module: &str) -> bool {
    // `Test` exports routines only, which are never barewords terms.
    !(module_imports_no_names(module) || module == "Test")
}

/// Whether a `use` in the statement list `body` may import a term or a type.
// Cost: O(n), n = statements of the list.
pub(super) fn imports_into(body: &[Stmt]) -> bool {
    body.iter().any(|stmt| match stmt {
        Stmt::Use { module, .. } => use_imports_terms(module),
        Stmt::LanguageVersion { .. } => true,
        _ => false,
    })
}

/// Whether a `BEGIN` of the unit compiles code the walk cannot see
/// (`BEGIN EVALFILE 'Recipe.rakumod'; class Build does Recipe { }`, #25978):
/// what that declares in a package, the rest of the unit names.
#[derive(Default)]
struct BeginCompiles {
    in_begin: bool,
    found: bool,
}

impl<'ast> Visit<'ast> for BeginCompiles {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        let outer = self.in_begin;
        self.in_begin |= matches!(
            stmt,
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                ..
            }
        );
        walk_stmt(self, stmt);
        self.in_begin = outer;
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        let outer = self.in_begin;
        self.in_begin |= matches!(
            expr,
            Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                ..
            }
        );
        walk_expr(self, expr);
        self.in_begin = outer;
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.found |= self.in_begin
            && matches!(
                kind,
                NameKind::Call | NameKind::UserRoutineCall | NameKind::Method
            )
            && matches!(name, "EVAL" | "EVALFILE" | "require");
    }
}

/// Whether a `BEGIN` of the unit `stmts` evaluates more source.
// Cost: O(n), n = size of the unit's AST.
pub(super) fn begin_compiles_more(stmts: &[Stmt]) -> bool {
    let mut begins = BeginCompiles::default();
    walk_stmts(&mut begins, stmts);
    begins.found
}

/// Whether the unit pulls in names the walk cannot see. A `use` below the top
/// level imports into its own statement list only, which the walk skips
/// instead (#13441).
struct UnseenImports<'u> {
    /// The unit's own statements.
    unit: &'u [Stmt],
    found: bool,
    /// How many statement lists below the unit's own the walk is in.
    depth: usize,
}

impl UnseenImports<'_> {
    // Cost: O(n), n = size of the unit's AST; an `import` of one of the
    // unit's modules adds as much.
    fn in_unit(stmts: &[Stmt]) -> bool {
        let mut unseen = UnseenImports {
            unit: stmts,
            found: false,
            depth: 0,
        };
        walk_stmts(&mut unseen, stmts);
        unseen.found
    }
}

impl<'ast> Visit<'ast> for UnseenImports<'_> {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        self.depth += 1;
        walk_stmts(self, body);
        self.depth -= 1;
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        match stmt {
            Stmt::Use { module, .. } if !use_imports_terms(module) || self.depth > 0 => {}
            Stmt::Import { module, .. } if exports_are_known(self.unit, module) => {}
            Stmt::Use { .. } | Stmt::Need { .. } | Stmt::Import { .. } => self.found = true,
            // A language version brings in the names of its revision.
            Stmt::LanguageVersion { .. } if self.depth == 0 => self.found = true,
            Stmt::SubDecl {
                name_expr: Some(_), ..
            } => self.found = true,
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::Call | NameKind::UserRoutineCall)
            && matches!(name, "require" | "import" | "need" | "use" | "EVALFILE")
        {
            self.found = true;
        }
    }
}

impl Interpreter {
    /// The bareword terms of the mainline that name nothing -- no type,
    /// routine, constant or other declaration of the unit, and nothing the
    /// interpreter already has in scope -- each with the line of a use.
    /// rakudo reports them at CHECK time as undeclared routines
    /// (X::Undeclared::Symbols), in one list with the unit's undeclared
    /// routine calls (`check_undeclared_symbols_with_guards`, #20060).
    // Cost: O(n * l), n = size of the unit's AST, l = cost of one
    // registry/env lookup.
    pub(crate) fn undeclared_terms_mainline(&self, stmts: &[Stmt]) -> Vec<(String, i64)> {
        if UnseenImports::in_unit(stmts) {
            return Vec::new();
        }
        let mut declared = scope_blind_declared_names(stmts);
        let types = crate::runtime::eval_check::unit_declared_types(stmts);
        declared.extend(types.types);
        declared.extend(types.packages);
        // A statement list a `use` imports into is not judged: the import is
        // lexical to it (#13441).
        self.undeclared_names_in(stmts, &declared, true, true, Some(&imports_into))
    }

    /// Refuses a mainline whose declarations name a type nothing declares
    /// (`my Foo $x`, `my Array[Numerix] $x`). rakudo rejects it while parsing,
    /// so it is reported alone, ahead of the CHECK-time list (#20068, #23416).
    /// `stmts` are in source order: a type declared further down does not count. Like the term check, a unit that imports names the walk
    /// cannot see is not judged.
    // Cost: O(n * k), n = size of the unit's AST, k = type captures in scope.
    pub(crate) fn check_mainline_undeclared_types(&self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        if UnseenImports::in_unit(stmts) {
            return Ok(());
        }
        let declared = crate::runtime::eval_check::unit_declared_types(stmts).types;
        let own = crate::runtime::eval_check::unit_declared_types(stmts);
        let types = TypeArgs::new(self, &declared, own, true).judging_parents(stmts);
        match scan(types, stmts).found {
            Some(found) => Err(self.types.undeclared_type_error(found)),
            None => Ok(()),
        }
    }
}
