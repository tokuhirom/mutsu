//! A regex literal matched against a string for a caller that keeps `$/`
//! itself: whether it matches, or its Match, with no variable set.

use super::super::*;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;
use crate::runtime::MatchTarget;
use crate::runtime::regex_types::RegexPattern;
use crate::value::ValueView;
use std::sync::Arc;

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
        let (parsed, text) = self.literal_plan(regex, subject)?;
        let _pin = MatchTarget::pin_subject(&text);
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
    /// The Match of `regex` in `subject`, a `Str`, or `Nil` without one, for
    /// a pattern that runs no user code; `$/` and the capture variables are
    /// the caller's to set. `None` as [`Self::regex_literal_matches`].
    // Cost: as `regex_literal_matches`, plus O(c), c = captures.
    pub(crate) fn regex_literal_match(&mut self, regex: &Value, subject: &Value) -> Option<Value> {
        let (parsed, text) = self.literal_plan(regex, subject)?;
        let _pin = MatchTarget::pin_subject(&text);
        let found = self.regex_match_with_parsed_captures(&parsed, text.as_str());
        if crate::runtime::runtime_init::take_pending_regex_error().is_some() {
            return None;
        }
        let Some(captures) = found else {
            return Some(Value::NIL);
        };
        if !captures.hash_captures().is_empty() {
            return None;
        }
        let target = captures.target_or_new(text.as_str());
        Some(
            Value::make_match_object_full_visible(
                captures.from as i64,
                captures.to as i64,
                &captures.positional,
                &captures.named,
                target,
            )
            .with_match_cursor_pos(captures.narrowed_pos()),
        )
    }

    /// The plan of the regex literal `regex` and the text of `subject`.
    // Cost: O(1) once the literal's plan is cached.
    fn literal_plan(
        &mut self,
        regex: &Value,
        subject: &Value,
    ) -> Option<(Arc<RegexPattern>, Arc<crate::value::StrBody>)> {
        let ValueView::Str(text) = subject.view() else {
            return None;
        };
        let text = Arc::clone(&text);
        let ValueView::Regex(pattern) = regex.view() else {
            return None;
        };
        let tree = regex.regex_source_tree()?;
        let facts = super::regex_value_memo::regex_value_facts(regex, tree, &pattern);
        if facts.string_path {
            return None;
        }
        let parsed = self.parse_regex_value_with_facts(&pattern, tree, &facts)?;
        Some((parsed, text))
    }

    /// Make `kept`, a Match [`Self::regex_literal_match`] built or `Nil`, the
    /// running frame's current match: `$/`, `$0`.. and `$<name>`.
    // Cost: O(c), c = its captures.
    pub(crate) fn file_kept_match(&mut self, kept: Value) {
        if kept.is_nil() {
            self.clear_match_state();
            return;
        }
        self.reset_capture_env_vars();
        let list = kept.match_list();
        if let Some(ValueView::Array(items, _)) = list.as_ref().map(Value::view) {
            for i in 0..items.len() {
                let capture = kept.lazy_match_positional_capture(i).unwrap_or(Value::NIL);
                self.env
                    .insert_sym(crate::symbol::wk::capture_index(i), capture);
            }
        }
        let named = kept.match_named();
        if let Some(ValueView::Hash(named)) = named.as_ref().map(Value::view) {
            for (k, v) in named.iter() {
                self.env.insert(format!("<{k}>"), v.clone());
            }
        }
        self.env.assign_match_var(kept);
    }
}
