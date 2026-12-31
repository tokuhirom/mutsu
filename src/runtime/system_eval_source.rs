//! Source EVAL entry points. Unit isolation lives in
//! `system_eval_string` and is shared with AST EVAL.

use super::*;

#[path = "system_eval_helpers.rs"]
mod helpers;

impl Interpreter {
    pub(super) fn eval_eval_string(&mut self, code: &str) -> Result<Value, RuntimeError> {
        self.eval_source_unit(code, false)
    }

    /// Run `code` as an `EVAL` unit. `plain`: it is called with the source
    /// alone, so a unit that only reads may skip what the full path prepares
    /// for the others (`eval_reads_lane`).
    // Cost: the parse and run of `code`.
    pub(super) fn eval_source_unit(&mut self, code: &str, plain: bool) -> Result<Value, RuntimeError> {
        // Leading blank lines stay: a diagnosis's `.line` counts them, as in
        // rakudo (#18870).
        // The text after a `=finish` is `$=finish`, as written.
        let source = if code.contains("=finish") {
            code
        } else {
            code.trim_end()
        };
        let parsed = match plain.then(|| self.eval_reads_lane(source)) {
            Some(super::eval_reads_lane::LaneAnswer::Ran(ran)) => return ran,
            Some(super::eval_reads_lane::LaneAnswer::Declined(parsed)) => parsed.map(|parse| *parse),
            None => None,
        };
        // An EVAL is a compunit of its own: a top-level `use` in it attaches
        // its LEAVE phasers to the EVAL, not to the enclosing program
        // (`runtime::attach_target`).
        //
        // What its `use` statements import is lexical to the EVAL too (#11069,
        // `runtime::eval_import_scope`). The scope is opened outside the
        // compunit, so a top-level `use` still sees no enclosing 'block'.
        self.with_eval_import_scope(|interp| {
            interp.run_compunit(|interp| interp.eval_eval_string_unit(source, parsed))
        })
    }

    fn eval_eval_string_unit(
        &mut self,
        source: &str,
        parsed: Option<super::eval_unit_parse::EvalParse>,
    ) -> Result<Value, RuntimeError> {
        let trimmed = source.trim();
        if trimmed == "<>" || trimmed == "<STDIN>" {
            return Err(RuntimeError::obsolete(
                trimmed,
                "lines() to read input, ('') to represent a null string or () to \
                 represent an empty list",
            ));
        }
        // The EVAL is the unit `$*CU` names while its BEGIN prologue and CHECK
        // phase run.
        let _unit = crate::unit_source_text::UnitSourceTextGuard::enter(source);
        self.isolated_eval_unit(|interp| interp.eval_eval_source(source, parsed))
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

    /// Parse (unless `parsed` holds the parse already) and run the source of a
    /// string `EVAL`. The packages its parse composes (ADR-19959) are its own:
    /// an `EVAL` its parse runs (a `BEGIN EVAL`) keeps its own apart.
    // Cost: the parse and run of `trimmed`.
    fn eval_eval_source(
        &mut self,
        trimmed: &str,
        parsed: Option<super::eval_unit_parse::EvalParse>,
    ) -> Result<Value, RuntimeError> {
        self.collect_pod_blocks(trimmed);
        let outer = std::mem::take(&mut self.dispatch.eval_unit_composed);
        let parsed = parsed.unwrap_or_else(|| self.parse_eval_unit(trimmed));
        let result = self.run_parsed_eval_unit(trimmed, parsed);
        self.dispatch.eval_unit_composed = outer;
        self.emit_parse_warnings(crate::parser::take_parse_warnings());
        result
    }
}
