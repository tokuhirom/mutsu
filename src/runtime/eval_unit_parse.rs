//! The parse of a string `EVAL`'s source, apart from its run: the lane for
//! units that only read (`eval_reads_lane`) judges the parsed statements, and
//! what it declines runs on the full path without a second parse
//! (ADR-23291 A1).

use super::*;
use std::sync::Arc;

/// The caller's names an `EVAL`'s source was parsed with.
pub(super) struct EvalParseNames {
    pub(super) op_names: Vec<String>,
    pub(super) caller_operators: crate::parser::CallerOperators,
    /// The types a REPL session's unit does not see.
    pub(super) session_hidden: Option<HashSet<String>>,
    scope_types: Vec<String>,
    value_terms: Vec<String>,
    world: Arc<crate::scope::CallerWorld>,
}

impl EvalParseNames {
    /// The scope the unit's RakuAST is finished in.
    // Cost: O(n), n = names of the calling scope.
    pub(super) fn frontend_scope(&self) -> crate::scope::NameScope {
        crate::rakuast::frontend::eval_scope(
            self.world.clone(),
            self.scope_types.clone(),
            self.value_terms.clone(),
            &self.op_names,
        )
    }
}

/// A parsed `EVAL` source. The worries of the parse are still pending in the
/// parser (`take_parse_warnings`).
pub(super) struct EvalParse {
    pub(super) result: Result<(Vec<Stmt>, Option<String>), RuntimeError>,
    pub(super) already_run_begins: usize,
    pub(super) names: EvalParseNames,
}

impl Interpreter {
    /// Parse `src` as the unit of an `EVAL` called from here.
    // Cost: the parse of `src`, plus O(r), r = registered routines (their
    // operator names).
    pub(super) fn parse_eval_unit(&mut self, src: &str) -> EvalParse {
        // Collect operator sub names so the parser recognizes them in EVAL context
        let op_names = self.collect_operator_sub_names();
        let caller_operators = self.caller_operators();
        // A source that spells no name looks none up while it parses: it
        // needs none of the caller's routine, term or type names (#22586).
        let nameless = crate::unit_source_text::source_names_nothing(src);
        let (user_sub_names, user_value_term_names) = if nameless {
            (Vec::new(), Vec::new())
        } else {
            let mut subs = self.collect_eval_user_sub_names();
            if src.contains("does") && self.reaches_does_handler() {
                subs.push(crate::ast::var_does::HANDLER.to_string());
            }
            (subs, self.collect_eval_user_value_term_names())
        };
        // Parsing and static module probes can reset parser import tables.
        // Capture the calling unit's names before either step. The
        // registry's share one value between EVALs (ADR-22586 D2).
        let mut scope_type_names = if nameless {
            Vec::new()
        } else {
            self.eval_caller_scope_type_names()
        };
        // A REPL session's unit does not know the main program's types
        // (`runtime::repl_session_scope`): `Out(...)` is a call there.
        // Nor a module's it has not merged (ADR-11136), which the parse of an
        // ordinary EVAL keeps knowing.
        let session_hidden = self.session_hidden_type_names();
        let (user_type_names, world_names) = if let Some(hidden) = &session_hidden {
            let visible = |name: &String| {
                !hidden.contains(name.as_str()) && !self.module_name_hidden_here(name)
            };
            scope_type_names.retain(&visible);
            self.eval_world_names_where(visible)
        } else {
            self.eval_world_names()
        };
        // Make module search paths visible to the parser so that `use Foo`
        // inside the EVAL'd code can resolve and register Foo's exported sub
        // names (needed for parenless calls like `use Foo; bar`).
        // A source that spells no compile-time code loads no module while it
        // parses, so it never reads the search paths (#22586).
        let may_read_compunit = crate::unit_source_text::source_may_read_compunit(src);
        if may_read_compunit {
            self.set_parser_lib_paths_for_parse();
        }
        crate::parser::set_parser_program_path(self.io.program_path.clone());
        // An EVAL'd `use` loads as the EVAL's parse reaches it (ADR-17558).
        // While the parse runs, a `BEGIN` it runs reads the EVAL unit's
        // pending `$*CU` (#20242). The EVAL's own parse retains its source
        // syntax for `$*CU` (ADR-17558 §7.24): a re-parse of the source would
        // not know the caller's operators and routines.
        // A unit whose source spells no compile-time code cannot read its
        // `$*CU` while it compiles: it skips the retention.
        let unit_parse = crate::unit_source_text::UnitParseGuard::enter(may_read_compunit);
        let outside_classes = src.contains('!') && !self.in_class_package();
        let takes_no_methods = ["method", "token", "rule", "regex", "$.", "@.", "%.", "&."]
            .iter()
            .any(|word| src.contains(word))
            && (self.frame_invocant().is_some() || !self.in_class_package());
        let experimental =
            crate::runtime::experimental_pragma::traits_enabled(self.executing_source_file_sym());
        // Only a name with a package asks for them.
        let packages = crate::qualified::is_qualified_str(src).then(|| self.eval_caller_packages());
        let (parse_result, already_run_begins) = self.parse_with_loader(|| {
            crate::parse_dispatch::parse_retaining_unit_syntax(src, || {
                crate::parser::set_eval_experimental(experimental);
                if outside_classes {
                    crate::parser::set_eval_outside_classes();
                }
                if takes_no_methods {
                    crate::parser::set_eval_takes_no_methods();
                }
                if let Some(packages) = packages {
                    crate::parser::set_eval_packages(packages);
                }
                crate::parser::parse_program_with_operators_and_user_subs(
                    src,
                    &op_names,
                    &caller_operators,
                    &user_sub_names,
                    &user_type_names,
                    &user_value_term_names,
                )
            })
        });
        drop(unit_parse);
        crate::parser::clear_parser_lib_paths();
        EvalParse {
            result: parse_result,
            already_run_begins,
            names: EvalParseNames {
                op_names,
                caller_operators,
                session_hidden,
                scope_types: scope_type_names,
                value_terms: user_value_term_names,
                world: world_names,
            },
        }
    }
}
