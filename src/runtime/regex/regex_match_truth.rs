//! Whether a regex literal matches a string, and nothing else: no Match, no
//! `$/`, no capture variables.

use super::super::*;
use crate::runtime::MatchTarget;
use crate::value::ValueView;

impl Interpreter {
    /// Whether `regex` matches `subject`, a `Str`, somewhere, for a caller
    /// that reads nothing of the match. The pattern must run no user code
    /// (`RegexTree::runs_no_user_code`), so nothing sees that `$/` and `$_`
    /// were not set. `None` when the value or its pattern is not one this
    /// answers, or when the match died: the caller matches in full.
    // Cost: O(1) setup for a subject matched recently (its MatchTarget is
    // cached per payload), O(n) the first time, n = chars of the subject;
    // plus the search.
    pub(crate) fn regex_literal_matches(&mut self, regex: &Value, subject: &Value) -> Option<bool> {
        let ValueView::Str(text) = subject.view() else {
            return None;
        };
        let ValueView::Regex(pattern) = regex.view() else {
            return None;
        };
        let tree = regex.regex_source_tree()?;
        let facts = super::regex_value_memo::regex_value_facts(regex, tree, &pattern);
        if facts.string_path {
            return None;
        }
        let _pin = MatchTarget::pin_subject(&text);
        let parsed = self.parse_regex_value_with_facts(&pattern, tree, &facts)?;
        let target = MatchTarget::new(text.as_str());
        let mut found = false;
        let walked = self.regex_spans_from_target(&parsed, &target, |_, _| {
            found = true;
            false
        });
        if !walked {
            found = self
                .regex_match_with_parsed_captures(&parsed, text.as_str())
                .is_some();
        }
        match crate::runtime::runtime_init::take_pending_regex_error() {
            Some(_) => None,
            None => Some(found),
        }
    }
}
