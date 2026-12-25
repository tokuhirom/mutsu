//! Native `.subst` over a `Str` invocant with a simple pattern/replacement.
//!
//! `"...".subst(/pat/, "repl")` previously always fell back to the interpreter's
//! `dispatch_subst` (see docs/vm-decoupling.md, lever A; `.subst` is the
//! highest-frequency residual method fallback). The substitution *engine* —
//! regex matching (`regex_find_first_from_with_captures`) and Match-object
//! construction — already
//! lives Interpreter-side because the operator form `s/.../.../ ` compiles to
//! `OpCode::Subst` and runs natively in `exec_subst_op`. This routes the common
//! `.subst` *method* call through the same building blocks instead of the
//! interpreter, falling back for anything that needs the interpreter's richer
//! handling (closure replacements, regex-with-adverbs objects, the
//! `:nth`/`:x`/`:c`/`:p`/`:ii`/`:mm`/`:ss` adverbs, non-`Str` invocants, …).
//!
//! The output is built to match `dispatch_subst` byte-for-byte (including its
//! `$/` policy: set on a single non-global match, left untouched on a global match, set to
//! `Nil` on no match), so this is a pure decoupling change with no behavioral
//! difference.

use super::*;
use crate::value::Value;

impl Interpreter {
    // Cost: O(n + r) plus per-match engine work, n = chars of the invocant,
    // r = replacements.
    /// The `Str.subst` row's fast path: `target.subst(pattern, replacement,
    /// :g?)` for a plain pattern and a literal replacement. Returns `None` for
    /// any other form, which the row answers through `dispatch_subst_row`.
    /// (It was also a VM-side name-matching interceptor that ran before the
    /// method table; ADR-11276 §9.206 retired that.)
    pub(crate) fn subst_row_fast_path(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // Only a plain string invocant. Other Cool types stringify in the
        // interpreter; keep the native path conservative.
        let ValueView::Str(text_arc) = target.view() else {
            return None;
        };
        let text = text_arc.to_string();

        // Split args into positionals and adverbs. Only `:g`/`:global` are
        // understood here; any other adverb (`:nth`/`:x`/`:c`/`:p`/`:ii`/…)
        // means fall back, because their selection semantics live in
        // `dispatch_subst`.
        let mut positional: Vec<&Value> = Vec::new();
        let mut global = false;
        for arg in args {
            if let ValueView::Pair(key, value) = arg.view() {
                match key.as_str() {
                    "g" | "global" => global = value.truthy(),
                    _ => return None,
                }
            } else {
                positional.push(arg);
            }
        }
        // `.subst` takes a pattern and an optional replacement; anything else is
        // unusual enough to defer.
        if positional.is_empty() || positional.len() > 2 {
            return None;
        }
        let pattern = positional[0];
        let replacement_val = positional.get(1).copied();
        // Only literal string (or absent) replacements. A closure replacement
        // needs `eval_subst_replacement`'s block call; numbers/other values are
        // rare enough to defer.
        let replacement_str = match replacement_val.map(Value::view) {
            None => String::new(),
            Some(ValueView::Str(s)) => s.to_string(),
            _ => return None,
        };

        match pattern.view() {
            // Plain (non-adverb) regex literal: `.subst(/pat/, ...)`.
            // A wrapped regex runs its wrappers in the interpreter's `.subst`.
            ValueView::Regex(_) if self.is_wrapped_regex(pattern) => None,
            ValueView::Regex(_) => {
                // A regex `.subst` performs a real match, so clear any stale
                // numeric/named capture vars from a previous match first (this
                // path bypasses `exec_subst_op`, which does the same).
                self.reset_capture_env_vars();
                // A regex closure's defining scope (captured lexicals and
                // `"..."` qq thunks) is live around the match, as for `~~`.
                Some(self.with_regex_closure_scope(Some(pattern.clone()), |me| {
                    me.native_subst_regex(&text, pattern, &replacement_str, global)
                }))
            }
            // Literal string pattern: pure string replacement, never touches `$/`.
            // Cost: O(n + r*m'), n = bytes of the invocant, r = replacements, m' =
            // bytes of the replacement (one grapheme-boundary-checked scan).
            ValueView::Str(pat) => {
                let pat = pat.as_str();
                if pat.is_empty() {
                    // Empty-pattern semantics (match between every char) differ
                    // from `str::replace`; let the interpreter handle it.
                    return None;
                }
                let limit = if global { None } else { Some(1) };
                let result = crate::builtins::grapheme_index::replace_graphemes(
                    &text,
                    pat,
                    &replacement_str,
                    limit,
                );
                Some(Ok(Value::str(result)))
            }
            _ => None,
        }
    }

    /// Native regex `.subst`. Mirrors the non-adverb path of `dispatch_subst`'s
    /// `Regex` branch.
    // Cost: O(n + r) plus per-match engine work, n = chars of the invocant,
    // r = matches; one shared MatchTarget for the scan and for every `$/` Match,
    // and the result is built in one pass.
    fn native_subst_regex(
        &mut self,
        text: &str,
        pattern: &Value,
        replacement_str: &str,
        global: bool,
    ) -> Result<Value, RuntimeError> {
        // Collect non-overlapping matches with their positional captures, using
        // the same iterative walk the operator form uses in `exec_subst_op`.
        let mut matches: Vec<(usize, usize, Vec<String>, crate::runtime::RegexCaptures)> =
            Vec::new();
        let mut pos = 0usize;
        // One target for the whole scan: the subject never changes, and building
        // it copies the whole string plus its char vector, so a per-match target
        // made a global substitution quadratic in subject length (#8247).
        let target = crate::runtime::MatchTarget::new(text);
        while let Some((start, end, caps, _named, spans)) = loan_env!(
            self,
            regex_find_first_from_with_all_captures_in_value(pattern, &target, pos)
        ) {
            pos = if end > start { end } else { start + 1 };
            matches.push((start, end, caps, spans));
            // A non-global `.subst` replaces only the first match, so scanning
            // on is pure waste -- and not harmless: a `{ ... }` block in the
            // pattern runs for every extra attempt
            // (`"aaa".subst(/( \w* { $d++ } )/, 'X')` left `$d` at 2 where raku
            // leaves it at 1).
            if !global {
                break;
            }
        }

        if matches.is_empty() {
            if let Some(err) = crate::runtime::runtime_init::take_pending_regex_error() {
                return Err(err);
            }
            // No match: the original string is returned. `$/` becomes an empty
            // List for a global subst (Rakudo: `$/` is always a List under `:g`),
            // or Nil for a non-global subst.
            let empty = if global {
                Value::array(Vec::new()).item()
            } else {
                Value::NIL
            };
            self.env_mut().assign_match_var(empty);
            return Ok(Value::str(text.to_string()));
        }

        // A non-global `.subst` replaces only the first match and sets `$/` to
        // that match; a global `.subst` replaces every match and leaves `$/`
        // untouched (matching `dispatch_subst`).
        let selected: &[(usize, usize, Vec<String>, crate::runtime::RegexCaptures)] =
            if global { &matches } else { &matches[..1] };

        // The kept text between matches is copied as byte slices of `text`;
        // the cursor turns the engine's char positions into byte offsets.
        let mut bytes = crate::runtime::char_byte_cursor::CharByteCursor::new(text);
        let mut result = String::with_capacity(text.len());
        let mut last_end = 0usize;
        for (start, end, _, _) in selected {
            let (kept_from, kept_to) = (bytes.byte_of(last_end), bytes.byte_of(*start));
            result.push_str(&text[kept_from..kept_to]);
            // The replacement string is literal: `'$0'` stays `$0` (Rakudo).
            result.push_str(replacement_str);
            last_end = *end;
        }
        result.push_str(&text[bytes.byte_of(last_end)..]);

        // `$/` policy: a non-global `.subst` sets it to the single (first) Match;
        // a global `.subst` sets it to a List of every Match object (matching
        // `s:g///` and Rakudo's `.subst(:g)` — `$/` is always a List, even for a
        // single match).
        let make_match = |start: usize, end: usize, caps: &crate::runtime::RegexCaptures| {
            Value::make_match_object_full_visible(
                start as i64,
                end as i64,
                &caps.positional,
                &caps.named,
                target.clone(),
            )
        };
        if global {
            let list: Vec<Value> = matches
                .iter()
                .map(|(start, end, _, caps)| make_match(*start, *end, caps))
                .collect();
            let slash = Value::array(list).item();
            self.env_mut().assign_match_var(slash.clone());
            self.publish_subst_capture_env(&slash);
        } else {
            let (start, end, _, caps) = &matches[0];
            let slash = make_match(*start, *end, caps);
            self.env_mut().assign_match_var(slash.clone());
            self.publish_subst_capture_env(&slash);
        }

        Ok(Value::str(result))
    }
}
