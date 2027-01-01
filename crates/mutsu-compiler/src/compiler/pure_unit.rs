//! The lean compile of a pure-expression unit (ADR-22586 D6), and the
//! unit-level hoist passes it skips.
//!
//! An `EVAL` whose unit is a single pure expression (literals, operators,
//! grouping and operator-routine calls; `eval_pure_unit` in the runtime)
//! declares nothing, so the passes that look for declarations, rebound
//! scalars, type aliases or a retry have nothing to find. Debug builds
//! compile such a unit both ways and assert the op sequences are equal.

use super::*;

impl Compiler {
    /// Compile the next unit as a pure expression: the caller has checked
    /// that every statement is a line marker or a pure expression.
    // Cost: O(1).
    pub fn mark_pure_expression_unit(&mut self) {
        self.pure_expression_unit = true;
    }

    /// Start another pure-expression unit on a compiler that has compiled one
    /// (ADR-23291 D4). Such a unit leaves nothing behind but the chunk it
    /// emitted, which `compile` handed out; the next one gets its own, stamped
    /// with its unit's file and revision.
    // Cost: O(1).
    pub fn begin_reused_unit(&mut self) {
        self.code = Self::new_chunk();
        // A one-expression unit fits; growing step by step reallocates both.
        self.code.ops.reserve(16);
        self.code.op_lines.reserve(16);
    }

    /// [`Compiler::compile`] for a pure-expression unit: no declaration
    /// pre-scans, no retry pass.
    // Cost: O(n), n = size of `stmts`.
    pub(super) fn compile_pure_unit(&mut self, stmts: &[Stmt]) -> (CompiledCode, CompiledFns) {
        #[cfg(debug_assertions)]
        let mut reference = {
            let mut full = self.clone();
            full.pure_expression_unit = false;
            full
        };
        let compiled = self.compile_unit(stmts);
        #[cfg(debug_assertions)]
        {
            let (full, _) = reference.compile(stmts);
            assert_eq!(
                format!("{:?}", compiled.0.ops),
                format!("{:?}", full.ops),
                "the lean compile of a pure-expression unit emitted other ops"
            );
        }
        compiled
    }

    /// The unit-level declaration hoists [`Compiler::compile_unit`] runs
    /// before the statements: `unit module` packaging, routine and type
    /// shells, `our` subs in nested blocks and typed `my` constraints.
    // Cost: O(n), n = size of `stmts`.
    pub(super) fn hoist_unit_declarations(&mut self, stmts: &[Stmt]) {
        let unit_split = self.unit_package_split(stmts);
        let outer_prefix =
            unit_split.is_some_and(|(pos, _)| Self::stmts_declare_routines(&stmts[..pos]));
        match unit_split {
            Some((pos, name_idx)) if outer_prefix => {
                // The runtime package is still GLOBAL here, which is where the
                // prefix's routines belong.
                self.hoist_sub_decls(&stmts[..pos], false);
                self.code.emit(OpCode::SetCurrentPackage { name_idx });
                self.hoist_sub_decls(&stmts[pos..], false);
            }
            Some((_, name_idx)) => {
                self.code.emit(OpCode::SetCurrentPackage { name_idx });
                self.hoist_sub_decls(stmts, false);
            }
            None => self.hoist_sub_decls(stmts, false),
        }
        // The routines of an `EVAL`'s unit go when the `EVAL` ends, so what
        // outlives it reads them as bindings too (#23952).
        if self.top_level_is_block_body || self.in_eval_unit {
            self.note_block_lexsubs(stmts);
        } else if unit_split.is_none() {
            self.note_hidden_lexsubs(stmts);
        }
        // Pre-register declaration-only shells of class/role declarations so a
        // mainline statement that runs before the textual declaration can
        // already construct the type (Raku type declarations are compile-time;
        // see `hoist_type_decl_shells`).
        match Self::leading_import_anchor(stmts) {
            Some(anchor) => {
                self.deferred_type_shells = Some(Vec::new());
                self.hoist_type_decl_shells(stmts);
                self.pending_type_shells = self.deferred_type_shells.take().unwrap_or_default();
                if !self.pending_type_shells.is_empty() {
                    self.type_shells_after = std::ptr::from_ref(anchor).addr();
                }
            }
            None => self.hoist_type_decl_shells(stmts),
        }
        // Register `our` subs declared inside nested blocks early so they are
        // reachable via `OUR::` before their declaring block runs (Raku
        // installs `our sub`s into the package at compile time).
        self.hoist_nested_our_subs(stmts);
        self.publish_nested_constants(stmts);
        // Hoist `my TYPE $var;` type constraints (see `hoist_typed_var_decls`).
        self.hoist_typed_var_decls(stmts);
        // The remaining hoist passes above want the package, but the prefix
        // statements themselves run outside it, so hand the runtime back to
        // GLOBAL for them. The `unit` declaration emits its own
        // `SetCurrentPackage` when execution reaches it, which closes the
        // window again for everything that follows.
        if outer_prefix {
            let global_idx = self.code.add_constant(Value::str("GLOBAL".to_string()));
            self.code.emit(OpCode::SetCurrentPackage {
                name_idx: global_idx,
            });
        }
    }
}
