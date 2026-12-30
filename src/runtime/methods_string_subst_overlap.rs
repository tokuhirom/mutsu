//! `.subst-mutate` with `:ov` / `:ex` (and `.subst` with their long names,
//! which rakudo does not refuse): the substitution of matches that overlap.
//!
//! Rakudo has one loop for every substitution. It writes the text between two
//! matches as `nqp::substr($str, $end-of-previous, $from - $end-of-previous)`.
//! For matches that overlap by one character that length is -1, which means
//! "to the end of the string", and any more is an error:
//! `$_ = "aaa"; .subst-mutate(/aa/, "q", :ov)` leaves `qaq`.

use super::methods_string_subst_repl::{SubstCaseTransforms, is_subst_callable};
use super::*;

/// Whether `args` ask for overlapping matches: a true `:ov`, `:ex` or one of
/// their long names.
// Cost: O(a), a = arguments.
pub(crate) fn wants_overlapping_matches(args: &[Value]) -> bool {
    args.iter().any(|arg| {
        matches!(arg.view(), ValueView::Pair(key, value)
            if matches!(key.as_str(), "ov" | "overlap" | "ex" | "exhaustive")
                && methods_match_dispatch::match_adverb_value(value).truthy())
    })
}

impl Interpreter {
    /// The string `target` becomes with the matches of `.match` replaced, and
    /// those matches. `args` are the arguments of `.subst-mutate`.
    // Cost: that of `.match`, plus O(n) per match for an overlap by one
    // character (the rest of the string is written again), n = graphemes of the
    // subject, plus one replacement per match.
    pub(crate) fn subst_overlapping(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Result<(String, Value), RuntimeError> {
        let mut transforms = SubstCaseTransforms::default();
        let mut match_args = Vec::new();
        let mut positional = Vec::new();
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) => {
                    let value = methods_match_dispatch::match_adverb_value(value);
                    if !transforms.read_adverb(key, &value) {
                        match_args.push(arg.clone());
                    }
                }
                _ => positional.push(arg.clone()),
            }
        }
        let text = target.to_string_value();
        if let Some(pattern) = positional.first() {
            match_args.push(pattern.clone());
        }
        let found = self.dispatch_match_method(target.clone(), &match_args)?;
        if !found.truthy() {
            return Ok((text, found));
        }
        let matches = match found.as_list_items() {
            Some(items) if !found.is_match_instance() => items.to_vec(),
            _ => vec![found.clone()],
        };
        let replacement = positional.get(1).cloned();
        let callable = replacement.as_ref().filter(|value| is_subst_callable(value));
        let fixed = match &replacement {
            Some(value) if callable.is_none() => self.stringify_value(value.clone())?,
            _ => String::new(),
        };
        let index = crate::builtins::grapheme_index::GraphemeIndex::build(&text);
        let mut result = String::new();
        let mut done = 0;
        for matched in &matches {
            let (Some(from), Some(to)) = (matched.match_from(), matched.match_to()) else {
                continue;
            };
            let between =
                crate::builtins::str_prim::nqp_substr_in(&text, &index, done, Some(from - done))?;
            result.push_str(&between.to_string_value());
            let new_text = match callable {
                Some(callable) => self.call_subst_replacement(callable, matched)?,
                None => fixed.clone(),
            };
            result.push_str(&transforms.apply(&new_text, &matched.to_string_value()));
            done = to;
        }
        let rest = crate::builtins::str_prim::nqp_substr_in(&text, &index, done, None)?;
        result.push_str(&rest.to_string_value());
        self.env.assign_match_var(found.clone().item());
        self.publish_subst_capture_env(&found);
        Ok((result, found))
    }

    /// What the replacement block `callable` answers for `matched`, which is
    /// `$/` while it runs.
    // Cost: one call, plus O(c), c = captures of the match.
    fn call_subst_replacement(
        &mut self,
        callable: &Value,
        matched: &Value,
    ) -> Result<String, RuntimeError> {
        self.reset_capture_env_vars();
        self.env.assign_match_var(matched.clone());
        self.publish_subst_capture_env(matched);
        let args = if self.subst_sub_takes_match(callable)? {
            vec![matched.clone()]
        } else {
            Vec::new()
        };
        let answer = self.vm_call_on_value(callable.clone(), args, None)?;
        self.subst_answer_text(answer)
    }

    /// The text of what a replacement block answered; `Nil` warns and is empty.
    // Cost: O(n), n = length of the text, plus the object's own `Str`.
    pub(super) fn subst_answer_text(&mut self, answer: Value) -> Result<String, RuntimeError> {
        if answer.is_nil() {
            self.raise_resumable_warning("Use of Nil in string context", Value::NIL)?;
            return Ok(String::new());
        }
        self.stringify_value(answer)
    }
}
