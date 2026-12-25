//! `$x ~~ &g` and `$x.match(&g)` of a named regex that carries a `.wrap`
//! chain (#24241).
//!
//! Rakudo calls the regex as a routine on a fresh cursor, so its wrappers run
//! like any other routine's. mutsu matches the pattern of the code object
//! directly. Here the outermost wrapper is called with a cursor at the start
//! of the subject; the terminal its `callsame` reaches is the ordinary match,
//! which scans the subject, with the wrap check switched off for that one
//! call. What the wrapper returns is the result of the match.

use std::cell::Cell;

use super::super::*;
use super::regex_token_method::{
    TokenWrapTerminal, failed_cursor_as_nil, token_wrap_cursor, token_wrap_package,
};

thread_local! {
    /// Set by the terminal just before it re-enters the match, and consumed by
    /// the first wrap check that match makes.
    static MATCH_WRAP_BYPASS: Cell<bool> = const { Cell::new(false) };
}

impl Interpreter {
    /// Match `subject` against the wrapped regex `regex` through its wrappers.
    /// Leaves `$/` as the match does and answers the Match, or `Nil`. `None`
    /// when `regex` has no wrapper, or is being matched by its own terminal.
    // Cost: O(1) while no routine of the program is wrapped; else a registry
    // probe, plus the wrappers and the match.
    pub(in crate::runtime) fn match_through_wrappers(
        &mut self,
        subject: &Value,
        regex: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.types.has_any_wrap_chains() || MATCH_WRAP_BYPASS.with(|flag| flag.replace(false)) {
            return None;
        }
        let ValueView::Routine {
            package,
            name,
            is_regex: true,
            ..
        } = regex.view()
        else {
            return None;
        };
        let key = token_wrap_package(regex, package.as_str());
        let chain = self
            .types
            .get_method_wrap_chain(&key, name.as_str(), 0)
            .filter(|chain| !chain.is_empty())?;
        let text = self.regex_match_text(subject);
        let called = self.call_wrapped_token_method_with_terminal(
            package,
            name.as_str(),
            vec![token_wrap_cursor(&text, 0)],
            &chain,
            TokenWrapTerminal::Match { subject, regex },
        );
        Some(called.map(|answer| {
            let answer = failed_cursor_as_nil(answer);
            if answer.is_match_instance() {
                self.env.assign_match_var(answer.clone());
                answer
            } else {
                self.clear_match_state();
                Value::NIL
            }
        }))
    }

    /// The matcher argument `matcher` of a string method (`.split(&g)`,
    /// `.match(&g, :g)`) called on `subject`, as a plain regex value. The
    /// wrappers of a named regex run once, as rakudo calls it for the first
    /// match; the method finds that match and the later ones itself. When the
    /// wrappers answer no match, the method gets a regex that matches nothing.
    // Cost: as `regex_routine_as_regex_value` with no wrapper; else as
    // `match_through_wrappers`.
    pub(in crate::runtime) fn matcher_argument(
        &mut self,
        subject: &Value,
        matcher: Value,
    ) -> Result<Value, RuntimeError> {
        if self.types.has_any_wrap_chains()
            && matches!(matcher.view(), ValueView::Routine { is_regex: true, .. })
        {
            let topic_match = self
                .env
                .get_sym(crate::symbol::wk::match_var())
                .cloned();
            let answer = self.match_through_wrappers(subject, &matcher).transpose()?;
            if answer.is_some() {
                self.env
                    .assign_match_var(topic_match.unwrap_or(Value::NIL));
            }
            if answer.is_some_and(|answer| answer.is_nil()) {
                return Ok(Value::regex("<!>".to_string()));
            }
        }
        Ok(self.regex_routine_as_regex_value(matcher))
    }

    /// The terminal of a wrapped match: the ordinary match of `subject`,
    /// without a second look at the wrappers.
    // Cost: as the match.
    pub(in crate::runtime) fn run_wrapped_match_terminal(
        &mut self,
        subject: &Value,
        regex: &Value,
    ) -> Result<Value, RuntimeError> {
        MATCH_WRAP_BYPASS.with(|flag| flag.set(true));
        let mut err = None;
        let matched = self.smart_match_into(subject, regex, &mut err);
        // A match that failed before its wrap check must not leave the flag
        // for an unrelated later one.
        MATCH_WRAP_BYPASS.with(|flag| flag.set(false));
        if let Some(err) = err {
            return Err(err);
        }
        if !matched {
            return Ok(Value::NIL);
        }
        Ok(self
            .env
            .get_sym(crate::symbol::wk::match_var())
            .cloned()
            .map_or(Value::NIL, Value::into_deref))
    }
}
