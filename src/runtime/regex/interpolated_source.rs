//! The compile errors of a string that a `<$var>` or `<@var>` assertion
//! reads as regex source (#25063).
//!
//! ```raku
//! my $source = "a **";
//! "a" ~~ /<$source>/;    # Quantifier quantifies nothing
//! ```
//!
//! Rakudo compiles the text as `EVAL "anon regex {  $source}"`, so an error
//! names an `EVAL_0` and shows that line. The structural parser that builds the
//! pattern is lenient; what it is given is checked here first, by the parser
//! that checks a regex literal.

use super::super::*;
use crate::runtime::builtins_eval_misc::{next_eval_unit_name, place_compile_failure};

thread_local! {
    /// Texts that were found well formed, so that one is parsed once.
    static WELL_FORMED: std::cell::RefCell<std::collections::HashSet<String>> =
        std::cell::RefCell::new(std::collections::HashSet::new());
}

/// How many texts [`WELL_FORMED`] holds before it starts over.
const WELL_FORMED_LIMIT: usize = 1024;

/// The unit rakudo compiles for the regex source `text`.
// Cost: O(n), n = length of `text`.
fn unit_of(text: &str) -> String {
    format!("anon regex {{  {text}}}")
}

/// The byte offset in `text` of the first code a regex from data may not hold.
// Cost: O(n), n = length of `text`.
fn code_offset(text: &str) -> usize {
    ["{", "$(", "@(", "::("]
        .iter()
        .filter_map(|code| text.find(code))
        .min()
        .unwrap_or(0)
}

impl Interpreter {
    /// The refusal of the regex source `text`, which holds code.
    // Cost: O(n), n = length of `text`.
    pub(in crate::runtime) fn regex_source_refusal(&self, text: &str) -> RuntimeError {
        let mut err = crate::runtime::regex_parser::RegexParser::make_security_policy_error();
        let unit = unit_of(text);
        let at = unit.len() - 1 - text.len() + code_offset(text);
        crate::runtime::system_eval_vars::place_error(&mut err, &unit, at);
        self.name_regex_source_error(&mut err, &unit);
        err
    }

    /// The compile error of the regex source `text`, if it has one.
    /// Code that `use MONKEY-SEE-NO-EVAL` admits is not looked at: a `BEGIN` in
    /// it would run here.
    // Cost: O(n) for a text not seen before, else a lookup; n = its length.
    pub(in crate::runtime) fn malformed_regex_source(&self, text: &str) -> Option<RuntimeError> {
        if WELL_FORMED.with(|seen| seen.borrow().contains(text))
            || crate::runtime::regex_parser::RegexParser::contains_dangerous_regex_code(text)
        {
            return None;
        }
        let unit = unit_of(text);
        let Err(failure) = crate::parser::parse_fragment_unfinalized(&unit) else {
            WELL_FORMED.with(|seen| {
                let mut seen = seen.borrow_mut();
                if seen.len() >= WELL_FORMED_LIMIT {
                    seen.clear();
                }
                seen.insert(text.to_string());
            });
            return None;
        };
        let mut err = RuntimeError::from(failure);
        self.name_regex_source_error(&mut err, &unit);
        Some(err)
    }

    /// Put `err`, a compile error in the source of a regex, in its `unit`.
    // Cost: O(n), n = length of `unit`.
    pub(in crate::runtime) fn name_regex_source_error(&self, err: &mut RuntimeError, unit: &str) {
        let name = self.absolutify_unit_name(&next_eval_unit_name());
        place_compile_failure(err, name, unit);
    }

    /// The undeclared variable `err` names, at its place in the source `text`.
    // Cost: O(n), n = length of `text`.
    pub(in crate::runtime) fn place_in_regex_source(
        &self,
        err: RuntimeError,
        text: &str,
    ) -> RuntimeError {
        let unit = unit_of(text);
        let mut err =
            crate::runtime::system_eval_vars::place_undeclared_variable(err, Some(&unit));
        self.name_regex_source_error(&mut err, &unit);
        err
    }
}
