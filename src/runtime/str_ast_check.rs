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
//! The check code queued with `$*CU.add-check-code` (by a `BEGIN` the parse
//! ran, or by a phaser) runs after the phasers, as a program's does (#20953).
//!
//! Only `Str.AST` reaches this: the analysis paths never parse with a loader
//! and never run code (docs/security.md).

use crate::value::ItemValueExt;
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
        let tree = self.run_str_ast_check_phasers(tree)?;
        self.run_str_ast_check_code(tree)
    }

    /// The `CHECK` phasers of the check phase (see
    /// [`Interpreter::run_str_ast_check_phase`]): the tree with those that ran
    /// marked, which is also the unit's tree `$*CU` is built from.
    // Cost: as [`Interpreter::run_str_ast_check_phase`].
    fn run_str_ast_check_phasers(&mut self, tree: Value) -> Result<Value, RuntimeError> {
        crate::unit_source_text::set_unit_tree(tree.clone());
        let ValueView::RakuAst(list) = tree.view() else {
            return Ok(tree);
        };
        if list.class != crate::rakuast::RakuAstClass::StatementList
            || !crate::rakuast::begin_ran_view::has_check_phaser(&crate::rakuast::Item::from_value(&tree))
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
            .map(|check| {
                // What the phaser declares itself (a helper `sub`, a `my`) it
                // can use; anything else must resolve without the unit.
                let mut own = Declared::default();
                own.visit_stmt(check);
                Named::of(check).names.iter().all(|(name, kind)| {
                    let bare_name = bare(name);
                    own.names.contains(bare_name)
                        || (!declared.names.contains(bare_name)
                            && self.resolves_without_unit(name, *kind))
                })
            })
            .collect();
        if !runs.contains(&true) {
            return Ok(tree);
        }
        // The marks are part of the tree the phasers see as `$*CU`, so a
        // rewrite keeps them.
        let marked = crate::rakuast::begin_ran_view::mark_check_phasers_ran(&crate::rakuast::Item::from_value(&tree), |n| runs[n]);
        crate::unit_source_text::set_unit_tree(marked.clone().to_value());
        for (check, _) in checks.iter().zip(&runs).rev().filter(|(_, runs)| **runs) {
            // Compiled as a unit's CHECK is, so what dies in it is
            // `X::Comp::BeginTime`.
            let mut compiler = crate::compiler::Compiler::new();
            compiler.set_current_package(self.current_package());
            compiler.is_mainline = true;
            let (code, compiled_fns) = compiler.compile(std::slice::from_ref(*check));
            self.run_nested(&code, &compiled_fns)?;
        }
        Ok(marked.to_value())
    }

    /// The end of the check phase: the closures a parse-time `BEGIN` or a
    /// `CHECK` phaser queued with `$*CU.add-check-code` run, after the
    /// phasers, as `OpCode::RunCheckCode` runs a program's (#20953); then the
    /// unit's sorries are reported. Answers the tree `.AST` returns: `tree`,
    /// or the one the phasers or closures rewrote `$*CU` into.
    // Cost: O(c) calls plus the closures' own cost, c = closures queued;
    // O(n * d) to fill a pending `$*CU`, n = nodes of the tree, d = scope
    // depth; O(n) to fingerprint a built `$*CU`.
    fn run_str_ast_check_code(&mut self, tree: Value) -> Result<Value, RuntimeError> {
        if crate::unit_source_text::has_queued_check_code() {
            crate::unit_source_text::fill_pending_cu(
                &|routine| self.unit_routine_imported(routine),
                &|name| self.has_class(name) || self.slang_minted_type(name),
            );
            let queued = crate::unit_source_text::take_check_code();
            crate::unit_source_text::publish_late_imports(
                queued.iter().map(|(_, cu)| cu),
                &|routine| self.unit_routine_imported(routine),
            );
            for (closure, _cu) in queued {
                self.vm_call_on_value(closure, Vec::new(), None)?;
            }
        }
        let rewritten = crate::unit_source_text::rewritten_cu();
        let (sorries, worries) = crate::unit_diagnostics::take();
        self.report_compile_diagnostics(sorries, worries)?;
        Ok((rewritten
            .and_then(|cu| crate::rakuast::begin_ran_view::compunit_statement_list(&crate::rakuast::Item::from_value(cu)))
            .unwrap_or(crate::rakuast::Item::from(tree))).to_value())
    }
}

impl Interpreter {
    /// Whether `name`, met in a `Str.AST` unit's `CHECK` phaser at the
    /// position `kind`, means the same before the unit has run: a dynamic
    /// variable, a core routine or type, or something the scope that called
    /// `.AST` provides (ADR-18342 D2). A name the unit imports is bound only
    /// when the unit runs, so it does not count.
    // Cost: O(l) for the caller's locals, l = their count; O(1) otherwise.
    fn resolves_without_unit(&self, name: &str, kind: NameKind) -> bool {
        let bare_name = bare(name);
        match kind {
            // Declarations and attributes are the phaser's own (`Declared`)
            // or none of the unit's business; a method, trait or operator is
            // looked up on what it applies to, a label or capture is local.
            NameKind::SubDecl
            | NameKind::Decl
            | NameKind::VarDecl
            | NameKind::Attribute
            | NameKind::Param
            | NameKind::BlockParam
            | NameKind::Method
            | NameKind::Trait
            | NameKind::Label
            | NameKind::Operator
            | NameKind::Regex
            | NameKind::Source
            | NameKind::LiteralRoutine
            | NameKind::CaptureVar => true,
            // A name computed at run time could be anything of the unit.
            NameKind::Symbolic => false,
            _ => {
                // `$*CU`: a dynamic variable resolves along the callers.
                let dynamic = name.trim_start_matches(['$', '@', '%', '&']).starts_with('*');
                let name = bare_name;
                dynamic
                    || crate::parser::dynamic_var_key(name).is_some()
                    || crate::known_types::is_known_type_constraint(name)
                    || name.starts_with("RakuAST::")
                    || name.starts_with("nqp::")
                    || Interpreter::is_builtin_function(name)
                    || matches!(name, "_" | "/" | "!" | "True" | "False" | "Nil" | "Empty")
                    || self.env.get(name).is_some()
                    || self
                        .running_code()
                        .is_some_and(|code| code.locals.iter().any(|local| bare(local) == name))
                    || self.env.get(&format!("&{name}")).is_some()
                    || self.has_function(name)
            }
        }
    }
}

/// The names statements declare (parameters included), sigils stripped.
#[derive(Default)]
struct Declared {
    names: std::collections::HashSet<String>,
}

impl<'ast> Visit<'ast> for Declared {
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(
            kind,
            NameKind::SubDecl | NameKind::Decl | NameKind::VarDecl | NameKind::Param | NameKind::BlockParam
        ) {
            self.names.insert(bare(name).to_string());
        }
    }
}

/// Every name a phaser mentions, as written, with where it was found.
#[derive(Default)]
struct Named {
    names: Vec<(String, NameKind)>,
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
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.names.push((name.to_string(), kind));
    }
}

/// `name` without a leading sigil or twigil.
// Cost: O(1).
fn bare(name: &str) -> &str {
    name.trim_start_matches(['$', '@', '%', '&', '*', '!', '.'])
}
