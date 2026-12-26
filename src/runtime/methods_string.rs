use super::*;
use super::methods_string_subst_repl::SubstCaseTransforms;
use crate::value::ValueView;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

impl Interpreter {
    /// Expand a `:nth`/`:st`/`:nd`/`:rd`/`:th` adverb argument into a list of
    /// 1-based match indices. Accepts an Int, an Array of Ints, or any Range
    /// variant (`:nth(1..3)`).
    /// Is `value` a `WhateverCode` (e.g. `*-1`)? Those carry a
    /// `__mutsu_callable_type` marker in their captured environment.
    pub(crate) fn is_whatever_code_value(value: &Value) -> bool {
        matches!(
            value.view(),
            ValueView::Sub(data)
                if matches!(
                    data.env.get("__mutsu_callable_type").map(Value::view),
                    Some(ValueView::Str(kind)) if kind.as_str() == "WhateverCode"
                )
        )
    }


    /// The largest `:nth` Range endpoint still expanded eagerly by
    /// [`crate::runtime::methods_string::subst_nth_indices`]. A substitution can never have more matches
    /// than the subject has characters, so anything past this is only ever
    /// clamped away — and expanding it costs 8 bytes per index.
    const NTH_EAGER_RANGE_LIMIT: i64 = 100_000;





    // Cost: the slow path for `.subst` (closure replacement, `:nth`/`:x`/`:c`/`:p`,
    // case adverbs, non-Str invocants); plain `Str.subst(Str|Regex, Str, :g?)` is
    // handled by `subst_row_fast_path`. See the per-pattern arms below.
    pub(crate) fn dispatch_subst(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // ADR-0051 P4: an `Instance` receiver whose ancestry does not
        // actually provide `.subst` (no `Cool` anywhere in its dispatch
        // chain) must not be answered here -- this function is
        // receiver-class-blind by construction (unconditional
        // `target.to_string_value()` below). `user_shadows_builtin`
        // already routes a plain (non-wildcard-handles)
        // class's `.subst` call past this function entirely; this direct
        // guard is the one the ADR also calls for, so it stays correct even
        // if reached by a future call path that skips those two gates. Real
        // Rakudo's `X::Method::NotFound` for the unresolved case is the
        // caller's responsibility once this returns the error below.
        if matches!(target.view(), ValueView::Instance { .. })
            && !self.e2_native_method_exists(&target, "subst")
        {
            let type_name = match target.view() {
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                _ => unreachable!(),
            };
            return Err(
                super::methods_signature_errors::make_method_not_found_error(
                    "subst", &type_name, false,
                ),
            );
        }
        let text = target.to_string_value();
        let mut positional: Vec<Value> = Vec::new();
        let mut global = false;
        let mut nth: Option<Vec<i64>> = None;
        // `:nth(*)` / `:nth(*-1)` / `:nth(2..*)` can only be resolved once the
        // match count is known, so keep the raw value for deferred resolution.
        let mut nth_deferred: Vec<Value> = Vec::new();
        let mut x_count: Option<Value> = None;
        let mut pos_start: Option<usize> = None;
        let mut continue_from: Option<usize> = None;
        let mut transforms = SubstCaseTransforms::default();
        let mut overlapping = false;
        for (at, arg) in args.iter().enumerate() {
            if let ValueView::Pair(key, value) = arg.view() {
                // Of a name passed twice, the last value counts.
                let named_again = |later: &Value| matches!(later.view(), ValueView::Pair(name, _) if name == key);
                if args[at + 1..].iter().any(named_again) {
                    continue;
                }
                let value = &crate::runtime::methods_match_dispatch::match_adverb_value(value);
                match key.as_str() {
                    "g" | "global" => global = value.truthy(),
                    "x" => x_count = Some(value.clone()),
                    // `:nth`, plus the ordinal aliases `:st`/`:nd`/`:rd`/`:th`, all
                    // select 1-based match indices. The argument may be an Int, a
                    // list of Ints, or a Range (`:nth(1..3)`).
                    "nth" | "st" | "nd" | "rd" | "th" => {
                        if is_deferred_nth_value(value) {
                            // Resolved later against the match count.
                            nth_deferred.push(value.clone());
                            nth.get_or_insert_with(Vec::new);
                        } else {
                            let idxs = subst_nth_indices(value);
                            nth.get_or_insert_with(Vec::new).extend(idxs);
                        }
                    }
                    "1st" | "first" if value.truthy() => nth = Some(vec![1]),
                    "2nd" | "second" if value.truthy() => nth = Some(vec![2]),
                    "3rd" | "third" if value.truthy() => nth = Some(vec![3]),
                    "4th" | "fourth" if value.truthy() => nth = Some(vec![4]),
                    "p" | "pos" => {
                        pos_start = Some(crate::value::match_helpers::grapheme_to_cp_index(&text, value.to_f64() as usize))
                    }
                    "c" | "continue" => {
                        continue_from = Some(crate::value::match_helpers::grapheme_to_cp_index(&text, value.to_f64() as usize))
                    }
                    // A substitution cannot overlap its matches: rakudo refuses
                    // the short adverbs (#18897), and only those.
                    "ov" | "ex" if value.truthy() => {
                        return Err(Self::str_subst_adverb_error(key.as_str(), value));
                    }
                    "overlap" | "exhaustive" if value.truthy() => overlapping = true,
                    key => {
                        transforms.read_adverb(key, value);
                    }
                }
            } else {
                positional.push(arg.clone());
            }
        }
        if overlapping {
            return Ok(Value::str(self.subst_overlapping(&target, args)?.0));
        }
        // The `:x` adverb must be an Int/Range (or Whatever); anything else
        // (e.g. a class instance) is an X::Str::Match::x error, mirroring `.match`.
        if let Some(x) = &x_count
            && !Self::is_valid_match_x_arg(x)
        {
            return Err(Self::str_match_x_error(x));
        }
        // `.subst` with no matcher at all resolves to no candidate — Rakudo
        // throws X::Multi::NoMatch (roast .../multi-no-match.t). (A bare pattern
        // with no replacement is still valid: replacement defaults to "".)
        let pattern = positional
            .first()
            .ok_or_else(|| super::methods_signature_errors::builtin_method_no_match(&target, "subst", args))?;
        let wrapped = self.wrapped_regex_in(pattern);
        // A named regex/token passed as a value (`&Named`, or a hash slot holding
        // it) is a `Routine` with `is_regex`. Normalize it to a `Regex` value
        // built from its source so the regex-pattern branch below drives the
        // substitution (mirrors `.match`); otherwise it fell through to the
        // literal-string branch and matched its stringified `sub ...` form.
        let pattern_owned: Value =
            self.regex_routine_as_regex_value(pattern.clone());
        let pattern = &pattern_owned;
        let replacement_val = positional.get(1).cloned();
        let is_closure = replacement_val
            .as_ref()
            .is_some_and(super::methods_string_subst_repl::is_subst_callable);
        // A replacement object is stringified through its `.Str` (#22560).
        let replacement_str = match replacement_val.as_ref() {
            Some(v) if !is_closure => self.stringify_value(v.clone())?,
            _ => String::new(),
        };

        // Helper to determine how many matches to use based on :x
        let resolve_x_count = |x: &Option<Value>| -> Option<(usize, usize)> {
            let inner = x.as_ref()?;
            match inner.view() {
                ValueView::Int(n) => Some((n as usize, n as usize)),
                ValueView::Str(s) if s.as_str() == "Inf" || s.as_str() == "*" => {
                    Some((0, usize::MAX))
                }
                ValueView::Whatever | ValueView::Sub(_) | ValueView::WeakSub(_) => {
                    Some((0, usize::MAX))
                }
                ValueView::Range(lo, hi) => {
                    if lo > hi {
                        Some((usize::MAX, 0)) // Empty range: always fail
                    } else {
                        Some((lo as usize, hi as usize))
                    }
                }
                ValueView::RangeExcl(lo, hi) => {
                    Some((lo as usize, (hi as usize).saturating_sub(1)))
                }
                ValueView::RangeExclStart(lo, hi) => Some(((lo as usize) + 1, hi as usize)),
                ValueView::RangeExclBoth(lo, hi) => {
                    Some(((lo as usize) + 1, (hi as usize).saturating_sub(1)))
                }
                _ => Some((inner.to_f64() as usize, inner.to_f64() as usize)),
            }
        };

        match pattern.view() {
            // Cost: O(n + r) plus per-match engine and replacement work, n = chars of
            // the invocant, r = matches: one leftmost scan over a shared MatchTarget
            // (`subst_scan_matches`), stopped as soon as the adverbs have what they
            // need.
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => {
                let pat: String = match pattern.view() {
                    ValueView::Regex(p) => p.to_string(),
                    ValueView::RegexWithAdverbs(a) => a.pattern.to_string(),
                    _ => unreachable!(),
                };
                let pat_global =
                    matches!(pattern.view(), ValueView::RegexWithAdverbs(a) if a.global) || global;
                // After a multi-match substitution `$/` is a List of Match objects
                // for `:g`/`:x`/multi-`:nth`, but a single Match for a single-index
                // `:nth` (even when combined with `:g`, e.g. `s:2nd:g/./Z/`).
                let nth_len = nth.as_ref().map(|v| v.len());
                // A deferred Range (`:nth(2..*)`) selects a span of matches, so
                // it is "multi" even though its indices are not known yet; a
                // deferred `Whatever` selects exactly one and is not.
                let deferred_nth_is_range = nth_deferred
                    .iter()
                    .any(deferred_nth_is_multi);
                let single_nth = nth_len == Some(1) && !deferred_nth_is_range;
                let nth_is_multi = nth_len.is_some_and(|n| n > 1) || deferred_nth_is_range;
                let result_is_list =
                    !single_nth && (pat_global || x_count.is_some() || nth_is_multi);
                let empty_match_var = |me: &mut Self| {
                    let v = if result_is_list {
                        Value::array(Vec::new()).item()
                    } else {
                        Value::NIL
                    };
                    me.env.assign_match_var(v);
                };

                let chars: Vec<char> = text.chars().collect();

                let has_adverbs = nth.is_some()
                    || x_count.is_some()
                    || pos_start.is_some()
                    || continue_from.is_some();

                if has_adverbs || pat_global {
                    // How many matches the adverbs can possibly use, so the
                    // scan stops there instead of running the pattern (and
                    // any `{ ... }` block in it) over the rest of the text.
                    let limit: Option<usize> = if !nth_deferred.is_empty() {
                        None
                    } else if let Some(list) = &nth {
                        Some(list.iter().copied().max().unwrap_or(0).max(0) as usize)
                    } else if let Some((_, hi)) = resolve_x_count(&x_count) {
                        Some(hi)
                    } else if !pat_global {
                        Some(1)
                    } else {
                        None
                    };
                    let from = pos_start.or(continue_from).unwrap_or(0);
                    let scan = move |me: &mut Self, pat: &str, text: &str| {
                        me.subst_scan_matches(pat, text, from, pos_start, limit)
                    };
                    let matches = match &wrapped {
                        Some(regex) => {
                            self.subst_through_wrappers(&target, regex, from, &pat, scan)?
                        }
                        None => scan(self, &pat, &text),
                    };
                    let Some(mut selected) = matches else {
                        // :p(N) with no match starting exactly at N.
                        empty_match_var(self);
                        return Ok(Value::str(text));
                    };

                    // Apply :c(N) - filter matches starting from character position N
                    if let Some(c) = continue_from {
                        selected.retain(|cap| cap.from >= c);
                    }

                    // If no :g, :x, :nth - single match mode
                    if !pat_global && x_count.is_none() && nth.is_none() {
                        selected.truncate(1);
                    }

                    // Resolve any deferred `:nth(*)` / `:nth(*-1)` now that the
                    // match count is known.
                    if !nth_deferred.is_empty() {
                        let total = selected.len();
                        let mut extra: Vec<i64> = Vec::new();
                        for spec in &nth_deferred {
                            let resolved = self.resolve_nth_value_indices(spec, total)?;
                            extra.extend(resolved.into_iter().map(|i| i as i64));
                        }
                        extra.sort_unstable();
                        nth.get_or_insert_with(Vec::new).extend(extra);
                    }

                    // Apply :nth - select specific 1-based match indices
                    if let Some(ref nth_list) = nth {
                        crate::runtime::methods_string_literal_subst::validate_subst_nth_list(nth_list)?;
                        let total = selected.len();
                        let mut indices: Vec<usize> = Vec::new();
                        for &n in nth_list {
                            // `nth_list` is validated ascending, so a repeat is adjacent.
                            if (n as usize) <= total && indices.last() != Some(&(n as usize - 1)) {
                                indices.push(n as usize - 1);
                            }
                        }
                        let new_selected: Vec<_> = indices
                            .iter()
                            .filter_map(|&i| selected.get(i).cloned())
                            .collect();
                        selected = new_selected;
                    }

                    // Apply :x(N) - select exactly N matches (or range)
                    if let Some((lo, hi)) = resolve_x_count(&x_count) {
                        let count = selected.len();
                        if count < lo {
                            empty_match_var(self);
                            return Ok(Value::str(text));
                        }
                        if count > hi {
                            selected.truncate(hi);
                        }
                    }

                    if selected.is_empty() {
                        empty_match_var(self);
                        return Ok(Value::str(text));
                    }

                    let replacement = super::methods_string_subst_repl::SubstReplacement {
                        value: &replacement_val,
                        is_closure,
                        text: &replacement_str,
                        transforms,
                    };
                    let result = self.subst_replace_matches(&chars, &selected, &text, replacement)?;
                    let match_var = subst_match_var(&selected, &text, result_is_list);
                    self.env.assign_match_var(match_var.clone());
                    self.publish_subst_capture_env(&match_var);
                    Ok(Value::str(result))
                } else if let Some(captures) = match &wrapped {
                    Some(regex) => {
                        let first = |me: &mut Self, pat: &str, text: &str| {
                            me.regex_match_with_captures(pat, text).map(|found| vec![found])
                        };
                        self.subst_through_wrappers(&target, regex, 0, &pat, first)?
                            .and_then(|found| found.into_iter().next())
                    }
                    None => self.regex_match_with_captures(&pat, &text),
                } {
                    // Set $/ to the match object
                    let match_obj = Value::make_match_object_full_visible(
                        captures.from as i64,
                        captures.to as i64,
                        &captures.positional,
                        &captures.named,
                        captures.target_or_new(&text),
                    )
                    .with_match_cursor_pos(captures.narrowed_pos());
                    self.env.assign_match_var(match_obj.clone());
                    let prefix: String = chars[..captures.from].iter().collect();
                    let suffix: String = chars[captures.to..].iter().collect();
                    let matched_text: String = chars[captures.from..captures.to].iter().collect();
                    let repl = self.eval_subst_replacement_cased(
                        &replacement_val,
                        is_closure,
                        &replacement_str,
                        &matched_text,
                        Some(&captures),
                        Some(&text),
                        transforms,
                        None,
                    )?;
                    // A closure replacement restores `$0`.. around its call;
                    // republish so they read this substitution's captures.
                    self.publish_subst_capture_env(&match_obj);
                    Ok(Value::str(format!("{}{}{}", prefix, repl, suffix)))
                } else {
                    empty_match_var(self);
                    Ok(Value::str(text))
                }
            }
            ValueView::Str(pat) => self.dispatch_subst_string_pattern(
                &text,
                pat.as_str(),
                global,
                &mut nth,
                &nth_deferred,
                &x_count,
                pos_start,
                continue_from,
                &replacement_val,
                is_closure,
                &replacement_str,
                transforms,
                &resolve_x_count,
            ),
            _ => {
                let pat_str = pattern.to_string_value();
                let repl = transforms.apply(&replacement_str, &pat_str);
                let limit = if global { None } else { Some(1) };
                if pat_str.is_empty() {
                    return Ok(Value::str(if global {
                        text.replace(&pat_str, &repl)
                    } else {
                        text.replacen(&pat_str, &repl, 1)
                    }));
                }
                Ok(Value::str(
                    crate::builtins::grapheme_index::replace_graphemes(
                        &text, &pat_str, &repl, limit,
                    ),
                ))
            }
        }
    }
}

/// Only reached for values [`is_deferred_nth_value`] rejected, so
/// every Range that gets here has a bounded, small upper end.
fn subst_nth_indices(value: &Value) -> Vec<i64> {
    match value.view() {
        ValueView::Int(n) => vec![n],
        ValueView::Array(items, _) => items.iter().map(|v: &Value| v.to_f64() as i64).collect(),
        ValueView::Range(lo, hi) => (lo..=hi).collect(),
        ValueView::RangeExcl(lo, hi) => (lo..hi).collect(),
        ValueView::RangeExclStart(lo, hi) => ((lo + 1)..=hi).collect(),
        ValueView::RangeExclBoth(lo, hi) => ((lo + 1)..hi).collect(),
        _ => vec![value.to_f64() as i64],
    }
}

/// Whether a `:nth` argument can only be turned into concrete indices once
/// the match count is known. `Whatever`/`WhateverCode` obviously can; so can
/// an unbounded Range: `:nth(2..*)` has an infinite upper end, and expanding
/// it eagerly asked for an `i64::MAX`-element `Vec` (a `capacity overflow`
/// abort). These go through `resolve_nth_value_indices`, which clamps every
/// Range flavour to the number of matches — the same resolution
/// `.match(:nth(...))` already uses. A small bounded Range stays on the
/// eager path, where its literal length also decides `result_is_list`.
pub(super) fn is_deferred_nth_value(value: &Value) -> bool {
    // Any Callable (`*-1`, a block `{2}`) is called once the match count
    // is known (`resolve_callable_nth`).
    if matches!(value.view(), ValueView::Whatever | ValueView::Sub(_)) {
        return true;
    }
    // A Seq (`1…3`) or lazy list has no eager expansion here either; the
    // shared resolver reads it, as `.match` does.
    if is_nth_sequence(value) {
        return true;
    }
    deferred_nth_range_end(value).is_some()
}

/// Whether a deferred `:nth` value selects a span of matches, so the
/// substitution's `$/` is a list: a Range too large to expand eagerly, or a
/// Seq / lazy list (`1…3`). A Callable or `*` selects one.
// Cost: O(1).
pub(super) fn deferred_nth_is_multi(value: &Value) -> bool {
    deferred_nth_range_end(value).is_some()
        || is_nth_sequence(value)
}

/// A Seq or lazy list, or an argument list that ends in one
/// (`:nth(1, 3 ... *)`).
// Cost: O(n), n = elements of a listed argument.
fn is_nth_sequence(value: &Value) -> bool {
    match value.view() {
        ValueView::Seq(_) | ValueView::LazyList(_) => true,
        ValueView::Array(items, _) => items
            .iter()
            .any(|item| matches!(item.view(), ValueView::LazyList(_))),
        _ => false,
    }
}

/// The upper endpoint of a `:nth` Range too large to expand eagerly, or
/// `None` when the value is not such a Range. Also the "this spec selects a
/// whole span of matches, not one" signal `result_is_list` needs.
pub(super) fn deferred_nth_range_end(value: &Value) -> Option<i64> {
    let hi = match value.view() {
        ValueView::Range(_, hi)
        | ValueView::RangeExcl(_, hi)
        | ValueView::RangeExclStart(_, hi)
        | ValueView::RangeExclBoth(_, hi) => hi,
        // A `GenericRange` was never expanded by `subst_nth_indices` at all
        // (it fell through to the numify-the-whole-value arm); the deferred
        // resolver understands it, including an `Inf`/`*` end.
        ValueView::GenericRange { .. } => return Some(i64::MAX),
        _ => return None,
    };
    (hi > crate::runtime::Interpreter::NTH_EAGER_RANGE_LIMIT).then_some(hi)
}

/// Build the `$/` value after a multi-match substitution. With a List-result
/// adverb (`:g`/`:x`/multi-`:nth`) `$/` is a (possibly empty) List of Match
/// objects; otherwise it is the single first Match, or Nil when nothing
/// matched.
///
/// A capture that carries no subject of its own (the literal `.subst` path
/// publishes bare spans) shares one built here from `text`. Building it
/// converts the whole subject, so one per capture made a `:g` over `r`
/// matches O(n * r) -- the quadratic #9143 removed from the scans and the
/// nightly `t/regex/subst/subst-slow-path-linear.t` caught coming back.
// Cost: O(n + r), n = chars of `text`, r = captures; the fallback subject is
// built at most once.
pub(super) fn subst_match_var(
    selected: &[RegexCaptures],
    text: &str,
    result_is_list: bool,
) -> Value {
    let fallback = std::cell::OnceCell::new();
    let to_match = |c: &RegexCaptures| {
        let target = c.target().cloned().unwrap_or_else(|| {
            fallback
                .get_or_init(|| crate::runtime::MatchTarget::new(text))
                .clone()
        });
        Value::make_match_object_full_visible(
            c.from as i64,
            c.to as i64,
            &c.positional,
            &c.named,
            target,
        )
        .with_match_cursor_pos(c.narrowed_pos())
    };
    if result_is_list {
        Value::array(selected.iter().map(to_match).collect()).item()
    } else if let Some(c) = selected.first() {
        to_match(c)
    } else {
        Value::NIL
    }
}
