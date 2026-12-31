//! The lane of string `EVAL` for units that only read (ADR-23291 amendment 1):
//! `EVAL '$x + 1'`, `EVAL '[1, 2, $n].sum'`, `EVAL 'f(3)'`.
//!
//! Such a unit reads variables and calls routines and methods. It declares and
//! imports nothing, so there is nothing for `isolated_eval_unit` to roll back
//! after it, and no code runs while it compiles that could see its RakuAST.
//! The lane parses and checks it as the full path does, inside the same frames,
//! and skips the snapshots, their restore and the RakuAST round trip.
//!
//! What it declines continues on the full path with the parse it made. It
//! declines before the unit runs, and a unit it runs is never run again.
//!
//! Debug builds take the skipped steps anyway and assert that they change
//! nothing (`eval_lane_audit`). A step added to the full path must say
//! whether a unit that only reads needs it.

use super::eval_unit_parse::EvalParse;
use super::*;

/// What [`Interpreter::eval_reads_lane`] made of a source.
pub(super) enum LaneAnswer {
    /// The unit ran.
    Ran(Result<Value, RuntimeError>),
    /// The full path runs it, with the parse if the lane made one.
    Declined(Option<Box<EvalParse>>),
}

/// Whether `src` may be a unit that only reads, before it is parsed. Refused:
/// blocks, statement separators, comments, pod, quotes and escapes that could
/// hold them, assignment, adverbs, code variables, private names, compile-time
/// code and a nested `EVAL` / `EVALFILE`.
// Cost: O(n), n = source length.
fn may_only_read(src: &str) -> bool {
    !src.is_empty()
        && !src.bytes().any(|b| b"{};#`\\=!&:^".contains(&b))
        && !src.contains("EVAL")
        // Perl's input operators, refused by name.
        && !matches!(src.trim(), "<>" | "<STDIN>")
        && !crate::unit_source_text::source_may_read_compunit(src)
}

/// Whether the unit gets a prelude (`inject_unit_preludes`), which declares.
/// Every name a prelude is asked for by has a capital letter in it.
// Cost: O(n) for a source without a capital letter; otherwise O(g * n), g =
// number of prelude gates, n = size of the unit.
fn wants_a_prelude(src: &str, stmts: &[Stmt]) -> bool {
    let asked = || {
        let mut prelude = Vec::new();
        crate::runtime::run_prelude::inject_unit_preludes(
            &crate::runtime::source_code_text::CodeText::from_unit(stmts),
            &mut prelude,
        );
        !prelude.is_empty() || crate::runtime::run_prelude_deparse::mentions_deparse(stmts)
    };
    if src.bytes().any(|b| b.is_ascii_uppercase()) {
        return asked();
    }
    debug_assert!(
        !asked(),
        "a prelude is asked for by a name with no capital: {src}"
    );
    false
}

impl Interpreter {
    /// Run `src`, the whole source of an `EVAL` called with nothing else, if
    /// its unit only reads. The unit's name and frames are in place.
    // Cost: O(n + r), n = source length, r = registered routines (their
    // operator names), plus the run; O(n) when the source does not qualify.
    pub(super) fn eval_reads_lane(&mut self, src: &str) -> LaneAnswer {
        if !may_only_read(src)
            || super::eval_expression_lane::lanes_off()
            || self.session_hidden_type_names().is_some()
        {
            return LaneAnswer::Declined(None);
        }
        let _unit = crate::unit_source_text::UnitSourceTextGuard::enter(src);
        // It imports nothing, so it has no import region of its own
        // (`with_eval_import_scope`), nor its caller's.
        let region = self.module.eval_unit_region.take();
        // From here to the run in the order of `isolated_eval_unit`.
        self.materialize_all_pending();
        let standalone_depth = self.module.standalone_eval_unit_depth.take();
        let through_caller = std::mem::take(&mut self.module.eval_through_caller);
        let scope = self.enter_lane_scope();
        let hidden = self.hide_from_lane_unit();
        let package = self.current_package_sym();
        // The unit runs under its own `fatal`.
        let fatal = std::mem::take(&mut self.module.fatal_mode);
        let lexical_fatal = std::mem::take(&mut self.module.lexical_fatal_mode);
        self.push_eval_caller_frames(through_caller);

        let parse = self.parse_eval_unit(src);
        let answer = if self.lane_admits(src, &parse) {
            LaneAnswer::Ran(self.run_compunit(|interp| interp.run_reading_unit(parse)))
        } else {
            LaneAnswer::Declined(Some(Box::new(parse)))
        };

        self.pop_eval_caller_frames(through_caller);
        self.module.fatal_mode = fatal;
        self.module.lexical_fatal_mode = lexical_fatal;
        self.set_current_package_sym(package);
        self.show_after_lane_unit(hidden);
        self.leave_lane_scope(scope);
        self.module.standalone_eval_unit_depth = standalone_depth;
        self.module.eval_unit_region = region;
        if matches!(answer, LaneAnswer::Declined(_)) {
            // The full path takes it.
            self.module.eval_through_caller = through_caller;
        }
        answer
    }

    /// Whether the lane runs the parsed unit: it parsed without a worry, only
    /// reads, needs no prelude and passes the checks that judge such a unit.
    // Cost: O(n), n = size of the unit, plus a registry lookup per call.
    fn lane_admits(&mut self, src: &str, parse: &EvalParse) -> bool {
        let Ok((stmts, None)) = &parse.result else {
            return false;
        };
        let worries = crate::parser::take_parse_warnings();
        if !worries.is_empty() {
            crate::parser::put_back_parse_warnings(worries);
            return false;
        }
        crate::runtime::eval_pure_unit::declares_nothing(stmts)
            && !wants_a_prelude(src, stmts)
            && self.check_eval_reads(stmts, false).is_ok()
            && self.check_eval_static_refutations(stmts, Some(src)).is_ok()
    }

    /// Run an admitted unit.
    // Cost: O(n), n = size of the unit, plus the run.
    fn run_reading_unit(&mut self, parse: EvalParse) -> Result<Value, RuntimeError> {
        #[cfg(debug_assertions)]
        let scope = parse.names.frontend_scope();
        let (stmts, _) = parse.result?;
        #[cfg(debug_assertions)]
        self.assert_lane_tree_agrees(&stmts, scope);
        #[cfg(debug_assertions)]
        let audit = self.begin_lane_audit();
        let unit_depth = self.block_scope_depth;
        let unstarted = std::mem::replace(&mut self.control.mainline_unstarted, false);
        // What it writes (`@a.push(1)` writes no variable) is the caller's.
        let mut writes = Vec::new();
        let ran = self.eval_unit_value(&stmts, &mut writes);
        self.control.mainline_unstarted = unstarted;
        self.settle_eval_unit_holders(unit_depth);
        #[cfg(debug_assertions)]
        self.end_lane_audit(audit, &ran);
        ran
    }

    /// `hide_dynamic_callers_local_subs`, with what brings the hidden ones
    /// back; `None` when there was nothing to hide.
    // Cost: O(s), s = routine-local subs and subsets registered (usually 0).
    fn hide_from_lane_unit(&mut self) -> Option<HiddenLocals> {
        let routines = self.snapshot_routine_registry();
        let subsets = self.hide_dynamic_callers_local_subs();
        let hid_routine = !std::sync::Arc::ptr_eq(&routines.0, &self.types.routines().functions);
        (hid_routine || !subsets.is_empty()).then_some(HiddenLocals { routines, subsets })
    }

    // Cost: O(1) when nothing was hidden; otherwise as
    // `restore_routine_registry_eval`.
    fn show_after_lane_unit(&mut self, hidden: Option<HiddenLocals>) {
        if let Some(HiddenLocals { routines, subsets }) = hidden {
            self.restore_routine_registry_eval(routines);
            self.types.restore_hidden_local_subsets(subsets);
        }
    }
}

/// The routine-local subs and subsets of the dynamic callers that an `EVAL`
/// does not see.
struct HiddenLocals {
    routines: RoutineRegistrySnapshot,
    subsets: Vec<(String, std::sync::Arc<SubsetDef>)>,
}
