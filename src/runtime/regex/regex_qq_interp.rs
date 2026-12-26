//! Matching [`RegexAtom::QqInterp`]: a `"..."` atom whose compiled qq thunk
//! is run when the atom is reached, not spliced into the pattern text before
//! the parse (see the variant's doc comment).
//!
//! Rakudo evaluates a `"..."` atom each time the cursor reaches it, so a code
//! block earlier in the pattern can change what it matches
//! (`/ x { $q = "b" } "$q" /` matches "xb"), and a quantified atom evaluates
//! once per iteration (#14510). Only a body of compile-time constants is
//! evaluated once, up front: Rakudo inlines it into the declarative prefix.

use super::super::*;
use crate::core_ext::RegexCapturesRegexBackrefScopeExt;

/// The value the match `caps` has for the variable `name` its pattern declares,
/// or `None` where the match has not reached the declaration.
// Cost: O(1).
fn matched_value(caps: Option<&RegexCaptures>, name: &str) -> Option<Value> {
    let vars = caps?.regex_vars();
    // A constant is kept under its spelling.
    vars.get(name)
        .or_else(|| vars.get(crate::term_names::term_spelling(name)?))
        .cloned()
}

impl Interpreter {
    /// The value of the variable `name` that the pattern matched by `caps`
    /// declares. A declaration at the start of a pattern runs before the match,
    /// into the environment; one that was not reached leaves `Any`.
    // Cost: O(1).
    pub(crate) fn pattern_variable_value(&self, caps: Option<&RegexCaptures>, name: &str) -> Value {
        matched_value(caps, name)
            .or_else(|| self.env.get(name).cloned())
            .or_else(|| self.env.get(crate::term_names::term_spelling(name)?).cloned())
            .map(Value::into_deref)
            .unwrap_or_else(|| Value::package(crate::sym!("Any")))
    }
}

impl Interpreter {
    /// What a scope install binds under the qq key `key` for the thunk
    /// `thunk`: the evaluated string for a body of compile-time constants
    /// (the pre-pass splices it in as a declarative literal), else the thunk
    /// itself, which [`Self::match_qq_interp_result`] runs at match time.
    /// `None` when a constant body's thunk throws (the pre-pass then falls
    /// back to its own reading of the atom).
    // Cost: O(b) for the body scan, b = its length, plus a constant body's
    // thunk run.
    pub(crate) fn regex_qq_install_value(&mut self, key: &str, thunk: &Value) -> Option<Value> {
        let body = key.strip_prefix(crate::meta_ns::MetaNs::RegexQq.prefix())?;
        if !self.qq_body_is_constant(body) {
            return Some(thunk.clone());
        }
        let result = self.call_sub_value(thunk.clone(), Vec::new()).ok()?;
        Some(Value::str(result.to_string_value()))
    }

    /// The end of the qq atom keyed `key` when it matches literally at `pos`:
    /// `Some(Some(end))` on a match, `Some(None)` on a mismatch, and `None`
    /// when nothing usable is installed (no binding, or the thunk threw), so
    /// the caller matches the atom's fallback instead. An installed thunk
    /// runs now; an installed string (a constant body) is compared as is.
    // Cost: O(r) plus the thunk's run, r = the result's length.
    pub(super) fn match_qq_interp_result(
        &mut self,
        key: Symbol,
        chars: &[char],
        pos: usize,
        ignore_case: bool,
        caps: Option<&RegexCaptures>,
    ) -> Option<Option<usize>> {
        let installed = self.env.get_sym(key)?.clone();
        let result = if installed.is_str_value() {
            installed
        } else {
            // The thunk is a block: its `$_` is the topic the regex runs
            // under (the `~~` subject, or the caller's `$_` for `.match`),
            // as rakudo's `"{ $_ }"` reads it, not the topic the thunk's
            // defining scope had.
            let topic = self.env.get("_").cloned().unwrap_or(Value::NIL);
            // ... and its `$/` is the match in progress, as a code block's
            // is: `'</' "$<start>" '>'` closes the tag the same match opened
            // (DOM::Tiny's rcdata/raw tokens, #20435).
            let mut saved: Vec<(String, Option<Value>)> = Vec::new();
            if let Some(caps) = caps {
                // The captures as a code block at this point sees them
                // (numbered captures settled).
                for (key, value) in crate::runtime::regex::regex_resolve::regex_capture_env_entries(&caps.inline_capture_view()) {
                    saved.push((key.clone(), self.env.get(&key).cloned()));
                    self.env.insert(key, value);
                }
            }
            let mut args = vec![topic];
            if key
                .as_str()
                .strip_prefix(crate::meta_ns::MetaNs::RegexQq.prefix())
                .is_some_and(crate::regex_qq_atoms::body_reads_positional_capture)
            {
                let published_match = caps
                    .and_then(|caps| caps.regex_vars().get(super::regex_eval::CODE_RAN_VAR))
                    .cloned()
                    .unwrap_or(Value::NIL);
                args.push(published_match);
            }
            // The variables of the pattern that the body names.
            if let ValueView::Sub(data) = installed.view() {
                let declared = data.params.iter().filter(|name| !matches!(name.as_str(), "_" | "/"));
                args.extend(declared.map(|name| self.pattern_variable_value(caps, name)));
            }
            let r = self.call_sub_value(installed, args);
            for (key, prior) in saved.into_iter().rev() {
                match prior {
                    Some(v) => self.env.insert(key, v),
                    None => self.env.remove(&key),
                };
            }
            Value::str(r.ok()?.to_string_value())
        };
        let ValueView::Str(text) = result.view() else {
            return None;
        };
        let end = if ignore_case {
            crate::regex_syntax::case_runs::casefold_text_end(chars, pos, &text)
        } else {
            let end = pos + text.chars().count();
            chars
                .get(pos..end)
                .is_some_and(|found| text.chars().eq(found.iter().copied()))
                .then_some(end)
        };
        let Some(end) = end else {
            return Some(None);
        };
        // The text's characters are whole ones of the subject.
        if end > pos
            && !(super::regex_helpers::is_grapheme_boundary(chars, pos)
                && super::regex_helpers::is_grapheme_boundary(chars, end))
        {
            return Some(None);
        }
        Some(Some(end))
    }
}
