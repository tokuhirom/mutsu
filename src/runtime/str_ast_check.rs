//! The CHECK phase of a `Str.AST` unit (ADR-18342 D6, #19127).
//!
//! Rakudo's `Str.AST` compiles the string, and the end of that compile runs
//! its `CHECK` phasers, newest first, with `$*CU` the unit's tree: a phaser
//! that rewrites `$*CU` changes the tree `.AST` returns. mutsu runs a unit's
//! top-level `CHECK` there too, on the interpreter that called `.AST`, in a
//! nested run (ADR-18342 D1), and returns the tree the phasers left.
//!
//! The unit itself has not run, so a phaser that names something the unit
//! declares (a routine, a variable, a type) cannot run here. It keeps its
//! place in the tree and runs when the tree is lowered, as before. The phasers
//! that ran are marked in the tree, so lowering does not run them again.
//!
//! Only `Str.AST` reaches this: the analysis paths never parse with a loader
//! and never run code (docs/security.md).

use super::*;
use crate::ast_visit::{NameKind, Visit};

impl Interpreter {
    /// Run the top-level `CHECK` phasers of `tree`, a `Str.AST` unit's
    /// `StatementList`, that name nothing the unit declares, newest first, with
    /// `$*CU` the unit's tree; answer the tree they left, with those phasers
    /// marked as run.
    // Cost: O(n) to lower the tree and scan it, n = its nodes; plus each
    // phaser's run.
    pub(crate) fn run_str_ast_check_phase(&mut self, tree: Value) -> Result<Value, RuntimeError> {
        let ValueView::RakuAst(list) = tree.view() else {
            return Ok(tree);
        };
        if list.class != crate::rakuast::RakuAstClass::StatementList
            || !crate::rakuast::begin_ran_view::has_check_phaser(&tree)
        {
            return Ok(tree);
        }
        let operators = self.collect_operator_sub_names();
        let names = crate::rakuast::frontend::lower_scope(&operators);
        // Lowering reads the unit's own `use v6.x`; the caller's revision is
        // what stays in force (as `restart_module_from_rewritten_cu` keeps it).
        let caller_version = crate::parser::current_language_version();
        let lowered = crate::rakuast::lower(&names, list);
        crate::parser::set_current_language_version(&caller_version);
        let Ok(stmts) = lowered else {
            return Ok(tree);
        };
        let checks: Vec<&Stmt> = stmts
            .iter()
            .filter(|stmt| matches!(stmt, Stmt::Phaser { kind: crate::ast::PhaserKind::Check, .. }))
            .collect();
        if checks.is_empty() {
            return Ok(tree);
        }
        let mut declared = Declared::default();
        for stmt in &stmts {
            if !matches!(stmt, Stmt::Phaser { kind: crate::ast::PhaserKind::Check, .. }) {
                declared.visit_stmt(stmt);
            }
        }
        let runs: Vec<bool> = checks
            .iter()
            .map(|check| !Named::of(check).names.iter().any(|name| declared.names.contains(name)))
            .collect();
        if !runs.contains(&true) {
            return Ok(tree);
        }
        // The marks are part of the tree the phasers see as `$*CU`, so a
        // rewrite keeps them.
        let marked = crate::rakuast::begin_ran_view::mark_check_phasers_ran(&tree, |n| runs[n]);
        let _unit = crate::unit_source_text::UnitSourceTextGuard::enter_tree(marked.clone());
        for (check, _) in checks.iter().zip(&runs).rev().filter(|(_, runs)| **runs) {
            // Compiled as a unit's CHECK is, so what dies in it is
            // `X::Comp::BeginTime`.
            let mut compiler = crate::compiler::Compiler::new();
            compiler.set_current_package(self.current_package());
            compiler.is_mainline = true;
            let (code, compiled_fns) = compiler.compile(std::slice::from_ref(*check));
            self.run_nested(&code, &compiled_fns)?;
        }
        let rewritten = crate::unit_source_text::rewritten_cu()
            .and_then(|cu| crate::rakuast::begin_ran_view::compunit_statement_list(&cu));
        Ok(rewritten.unwrap_or(marked))
    }
}

/// The names a unit's statements declare, sigils stripped.
#[derive(Default)]
struct Declared {
    names: std::collections::HashSet<String>,
}

impl<'ast> Visit<'ast> for Declared {
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::SubDecl | NameKind::Decl | NameKind::VarDecl) {
            self.names.insert(bare(name).to_string());
        }
    }
}

/// Every name a phaser mentions, sigils stripped.
#[derive(Default)]
struct Named {
    names: Vec<String>,
}

impl Named {
    // Cost: O(n), n = size of `stmt`.
    fn of(stmt: &Stmt) -> Self {
        let mut named = Self::default();
        named.visit_stmt(stmt);
        named
    }
}

impl<'ast> Visit<'ast> for Named {
    fn visit_name(&mut self, name: &str, _kind: NameKind) {
        self.names.push(bare(name).to_string());
    }
}

/// `name` without a leading sigil or twigil.
// Cost: O(1).
fn bare(name: &str) -> &str {
    name.trim_start_matches(['$', '@', '%', '&', '*', '!', '.'])
}
