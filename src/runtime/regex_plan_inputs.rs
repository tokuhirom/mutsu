//! The runtime half of ADR-17640 §2.1: the `MUTSU_PRECOMP_VERIFY` check that
//! a memoized regex plan's recorded questions still get their recorded
//! answers. The replay itself lives with the parser
//! (`regex_syntax::parse::regex_plan_replay`).

use crate::regex_syntax::parse::regex_parser::RegexParser;
use crate::regex_syntax::plan_inputs::PlanInputs;

impl super::Interpreter {
    /// `MUTSU_PRECOMP_VERIFY`: a plan served from the parse memo under the
    /// token generation it was parsed in must still get every recorded answer
    /// it got then. A mismatch means a question's answer moved without the
    /// generation moving, so the memo itself would be serving a stale plan,
    /// and a stored plan would too. Exits 70, like a compiled-section
    /// mismatch.
    // Cost: O(1) with verify off; as `plan_inputs_still_hold` with it on.
    pub(super) fn verify_plan_inputs_hold(&self, pattern: &str, inputs: &PlanInputs) {
        if !super::module_bytecode::verify_enabled() || inputs.uncacheable {
            return;
        }
        if !RegexParser::new(Some(self)).plan_inputs_still_hold(inputs) {
            eprintln!(
                "precomp verify: the recorded inputs of regex plan {pattern:?} no longer hold \
                 under the generation it was parsed in: {:?}",
                inputs.questions
            );
            std::process::exit(70);
        }
    }
}
