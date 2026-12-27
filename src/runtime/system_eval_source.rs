//! Source EVAL entry points. Unit isolation lives in
//! `system_eval_string` and is shared with AST EVAL.

use super::*;

#[path = "system_eval_helpers.rs"]
mod helpers;

impl Interpreter {
    pub(super) fn eval_eval_string(&mut self, code: &str) -> Result<Value, RuntimeError> {
        // An EVAL is a compunit of its own: a top-level `use` in it attaches
        // its LEAVE phasers to the EVAL, not to the enclosing program
        // (`runtime::attach_target`).
        //
        // What its `use` statements import is lexical to the EVAL too (#11069,
        // `runtime::eval_import_scope`). The scope is opened outside the
        // compunit, so a top-level `use` still sees no enclosing 'block'.
        self.with_eval_import_scope(|interp| {
            interp.run_compunit(|interp| interp.eval_eval_string_unit(code))
        })
    }

    fn eval_eval_string_unit(&mut self, code: &str) -> Result<Value, RuntimeError> {
        let trimmed = code.trim();
        if trimmed == "<>" || trimmed == "<STDIN>" {
            return Err(RuntimeError::obsolete(
                trimmed,
                "lines() to read input, ('') to represent a null string or () to \
                 represent an empty list",
            ));
        }
        // The EVAL is the unit `$*CU` names while its BEGIN prologue and CHECK
        // phase run.
        // Leading blank lines stay: a diagnosis's `.line` counts them, as in
        // rakudo (#18870).
        // The text after a `=finish` is `$=finish`, as written.
        let source = if code.contains("=finish") {
            code
        } else {
            code.trim_end()
        };
        let _unit = crate::unit_source_text::UnitSourceTextGuard::enter(source);
        self.isolated_eval_unit(|interp| interp.eval_eval_source(source))
    }

    /// Record the classes a dying declaration added, if an `EVAL` unit is
    /// compiling it (see `ModuleState::eval_failed_classes`).
    // Cost: O(c), c = classes registered.
    pub(crate) fn note_failed_eval_class_decl(
        &mut self,
        classes_before: &crate::runtime::registry::ClassTable,
    ) {
        if self.env.get("__mutsu_in_eval").is_none_or(|v| !v.truthy()) {
            return;
        }
        let added: Vec<String> = self
            .types.registry()
            .classes
            .keys()
            .filter(|name| !classes_before.contains_key(name))
            .cloned()
            .collect();
        self.module.eval_failed_classes.extend(added);
    }

    /// Parse and run the source of a string `EVAL`.
    // Cost: the parse and run of `trimmed`.
    fn eval_eval_source(&mut self, trimmed: &str) -> Result<Value, RuntimeError> {
        self.collect_pod_blocks(trimmed);
        // Collect operator sub names so the parser recognizes them in EVAL context
        let op_names = self.collect_operator_sub_names();
        let caller_operators = self.caller_operators();
        let result = self.parse_and_eval_with_operators(trimmed, &op_names, &caller_operators);
        self.emit_parse_warnings(crate::parser::take_parse_warnings());
        result
    }

    /// Parse and run `src`, an `EVAL`'s code. The packages its parse composes
    /// (ADR-19959) are its own: an `EVAL` its parse runs (a `BEGIN EVAL`)
    /// keeps its own apart.
    // Cost: the parse and run of `src`.
    pub(super) fn parse_and_eval_with_operators(
        &mut self,
        src: &str,
        op_names: &[String],
        caller_operators: &crate::parser::CallerOperators,
    ) -> Result<Value, RuntimeError> {
        let outer = std::mem::take(&mut self.dispatch.eval_unit_composed);
        let result = self.parse_and_eval_unit(src, op_names, caller_operators);
        self.dispatch.eval_unit_composed = outer;
        result
    }
}
