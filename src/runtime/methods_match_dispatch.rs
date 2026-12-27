use super::*;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

impl Interpreter {
    /// Dispatch .match method
    // Cost: O(1) setup plus the engine's cost for a `Str` invocant matched
    // recently (its MatchTarget is cached per payload and shared by every
    // returned Match); O(n) setup the first time, n = chars of the invocant.
    // `:g` is O(r) plus per-match engine work, r = matches; `:ov`/`:ex` collect
    // every end at every start and then sort, O(r log r) plus engine work. A
    // `while .match(/.../, :p($p))` tokenizer loop is O(n + r) setup in total.
    pub(crate) fn dispatch_match_method(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.is_empty() {
            return Ok(Value::NIL);
        }
        // `[$object, 1].match(...)` reads what each element answers for `Str`.
        let target = if Self::list_str_needs_interpreter(&target) {
            self.resolve_list_element_stringifiers(&target)?
        } else {
            target
        };
        let text = crate::runtime::MatchTarget::primed_subject(&target);
        let mut overlap = false;
        let mut exhaustive = false;
        let mut global = false;
        let mut anchored_pos: Option<usize> = None;
        let mut continue_pos: Option<usize> = None;
        let mut repeat_bounds: Option<(usize, Option<usize>)> = None;
        let mut nth_arg: Option<Value> = None;
        let mut pattern_arg: Option<&Value> = None;
        for arg in args {
            if let ValueView::Pair(key, value) = arg.view() {
                let value = &match_adverb_value(value);
                if (key == "ov" || key == "overlap") && value.truthy() {
                    overlap = true;
                } else if (key == "ex" || key == "exhaustive") && value.truthy() {
                    exhaustive = true;
                } else if key == "p" || key == "pos" {
                    anchored_pos = Some(crate::builtins::grapheme_index::char_position(&text, value.to_f64() as usize));
                } else if key == "c" || key == "continue" {
                    continue_pos = Some(crate::builtins::grapheme_index::char_position(&text, value.to_f64() as usize));
                } else if (key == "g" || key == "global") && value.truthy() {
                    global = true;
                } else if key == "x" {
                    if !Self::is_valid_match_x_arg(value) {
                        // Rakudo's `Str.match` *returns* the Failure rather than
                        // throwing eagerly; it only blows up when used.
                        return Ok(Self::str_match_x_failure(value));
                    }
                    repeat_bounds = Self::parse_match_repeat_bounds(value);
                } else if key == "nth" || key == "st" || key == "nd" || key == "rd" || key == "th" {
                    // `:nth(N)` and its ordinal shortcuts `:1st`/`:2nd`/`:3rd`/`:Nth`
                    // (which parse as `st => 1`, `nd => 2`, `rd => 3`, `th => N`) all
                    // select the 1-based Nth match.
                    nth_arg = Some(value.clone());
                }
                continue;
            }
            if pattern_arg.is_some() {
                return Err(super::methods_signature_errors::builtin_method_no_match(
                    &target, "match", args,
                ));
            }
            pattern_arg = Some(arg);
        }
        let Some(pattern) = pattern_arg else {
            return Ok(Value::NIL);
        };
        // A wrapped regex runs its wrappers once. Without an adverb their Match
        // is the answer.
        let pattern = if !(global || overlap || exhaustive)
            && repeat_bounds.is_none()
            && nth_arg.is_none()
            && anchored_pos.is_none()
            && continue_pos.is_none()
        {
            if let Some(found) = self.match_wrapped_regex(pattern, &text) {
                let found = found?;
                return Ok(self.publish_wrapped_match(found));
            }
            pattern
        } else {
            // The wrappers' cursor starts where the search does.
            let start = anchored_pos.or(continue_pos).unwrap_or(0);
            if let Some(done) = self.method_through_regex_wrappers(&target, "match", args, start) {
                return done;
            }
            pattern
        };
        let pat: String = match pattern.view() {
            ValueView::Regex(p) => p.to_string(),
            ValueView::RegexWithAdverbs(a) => a.pattern.to_string(),
            // Str patterns are treated as literal strings in Raku regex,
            // so wrap them in quotes to prevent regex metachar interpretation
            // (e.g., spaces are insignificant in Raku regex but significant in literals)
            ValueView::Str(p) => {
                // Escape any single quotes in the pattern, then wrap in quotes
                let escaped = p.replace('\'', "\\'");
                format!("'{}'", escaped)
            }
            // A named regex/token passed as a value — `&Named`, or a hash/array
            // slot holding it (`%searchSub{$type}`) — is a `Routine` with
            // `is_regex`. Extract its regex source and match with THAT, so the
            // returned Match carries the named regex's own captures at top level
            // (mirroring the smartmatch `$str ~~ &Named` path). Without this the
            // Routine fell through to the literal-string arm below and matched its
            // stringified form (`sub Named (...) {...}`) → never matched.
            ValueView::Routine {
                is_regex: true,
                name,
                package,
                captured_regex,
            } => {
                // Prefer the reference's own captured identity (#8680) over a
                // fresh by-name lookup, which would resolve to whatever
                // declaration is CURRENTLY registered under this short name
                // rather than the one this particular `&NAME` was bound to.
                let resolved = captured_regex
                    .and_then(|v| Self::regex_pattern_of_value(v))
                    .or_else(|| {
                        let qualified =
                            crate::qualified::qualified_text(package.resolve(), name.resolve())
                                .as_str()
                                .to_string();
                        self.extract_token_regex_pattern(&qualified)
                            .or_else(|| self.extract_token_regex_pattern(name.as_str()))
                    });
                match resolved {
                    Some(p) => p,
                    None => {
                        let escaped = pattern.to_string_value().replace('\'', "\\'");
                        format!("'{}'", escaped)
                    }
                }
            }
            // An *undefined* matcher (Nil, or a bare type object like `Any`)
            // resolves to no `.match` candidate — Rakudo throws X::Multi::NoMatch
            // rather than hanging (roast .../multi-no-match.t).
            ValueView::Nil | ValueView::Package(_) => {
                return Err(super::methods_signature_errors::builtin_method_no_match(
                    &target, "match", args,
                ));
            }
            // Any other *defined* matcher (an Int, a list, ...) is coerced to its
            // string form and matched literally: `"1 2 3".match([1,2,3])` matches
            // `[1,2,3].Str` (= "1 2 3"), and `"x123y".match(123)` matches "123".
            _ => {
                let escaped = pattern.to_string_value().replace('\'', "\\'");
                format!("'{}'", escaped)
            }
        };
        if global || overlap || exhaustive || repeat_bounds.is_some() || nth_arg.is_some() {
            self.reset_capture_env_vars();
            // `:c(N)` / `:pos(N)` start the scan at N; `:pos` also anchors the
            // first match there, and the later ones continue after it (#18883).
            let scan_from = continue_pos.or(anchored_pos).unwrap_or(0);
            let mut selected = if exhaustive {
                self.regex_match_all_with_captures_from(&pat, &text, scan_from)
            } else if overlap {
                self.regex_match_overlapping_from(&pat, &text, scan_from, crate::runtime::regex::MatchWalk::OverlapStart)
            } else {
                // Plain `:g` (and `:nth` / `:x`, which index into the ordered
                // non-overlapping match list): keep the canonical greedy/frugal
                // match at each start so a top-level `.*?` matches minimally.
                // The scan skips a start a previously accepted match already
                // covers, so the pattern is never run for a match that would be
                // discarded (a `{ ... }` block in it would have run anyway).
                self.regex_match_non_overlapping_from(&pat, &text, scan_from)
            };
            if let Some(err) = crate::runtime::runtime_init::take_pending_regex_error() {
                return Err(err);
            }
            if continue_pos.is_none()
                && let Some(pos) = anchored_pos
                && selected.first().is_some_and(|first| first.cursor_from() != pos)
            {
                selected.clear();
            }
            // A Callable `:nth` stands for its answer from here on, so a
            // single-index answer yields a single Match.
            let mut nth_out_of_range = false;
            if let Some(nth_val) = nth_arg.take() {
                let callable = matches!(nth_val.view(), ValueView::Sub(_));
                nth_out_of_range = callable && selected.is_empty();
                let resolved = self.resolve_callable_nth(&nth_val, selected.len())?;
                if callable && crate::runtime::match_nth_callable::callable_nth_out_of_range(&resolved, selected.len()) {
                    nth_out_of_range = true;
                    selected.clear();
                }
                nth_arg = Some(resolved);
            }
            // Apply :nth filtering before :x bounds. An index below 1 is an
            // error even where nothing matched.
            if let Some(ref nth_val) = nth_arg
                && !nth_out_of_range
            {
                let indices = self.resolve_nth_value_indices(nth_val, selected.len())?;
                selected = indices
                    .into_iter()
                    .filter_map(|i| {
                        if i >= 1 && i <= selected.len() {
                            Some(selected[i - 1].clone())
                        } else {
                            None
                        }
                    })
                    .collect();
            }
            if let Some((min_required, max_to_return)) = repeat_bounds {
                let Some(restricted) =
                    Self::select_matches_by_repeat_bounds(selected, min_required, max_to_return)
                else {
                    // Rakudo answers an empty list when `:x` is not satisfied.
                    let none = Value::array(Vec::new());
                    self.env.assign_match_var(none.clone());
                    return Ok(none);
                };
                selected = restricted;
            }
            if selected.is_empty() {
                // :nth with a single index returns Nil; a list of indices (a
                // List, Seq or Range) returns the empty list, as `:g` does.
                if nth_arg.as_ref().is_some_and(is_single_nth)
                    && repeat_bounds.is_none()
                {
                    self.env.assign_match_var(Value::NIL);
                    return Ok(Value::NIL);
                }
                let none = Value::array(Vec::new());
                self.env.assign_match_var(none.clone());
                return Ok(none);
            }
            let matches: Vec<Value> = selected
                .iter()
                .map(|c| {
                    Value::make_match_object_full_visible(
                        c.from as i64,
                        c.to as i64,
                        &c.positional,
                        &c.named,
                        c.target_or_new(&text),
                    )
                    .with_match_cursor_pos(c.narrowed_pos())
                })
                .collect();
            // :nth with a single Int returns a single Match, not an array
            if let Some(ref nth_val) = nth_arg
                && is_single_nth(nth_val)
                && repeat_bounds.is_none()
            {
                if matches.len() == 1 {
                    let result = matches.into_iter().next().unwrap();
                    self.env.assign_match_var(result.clone());
                    return Ok(result);
                } else {
                    self.env.assign_match_var(Value::NIL);
                    return Ok(Value::NIL);
                }
            }
            let result = Value::array(matches);
            self.env.assign_match_var(result.clone());
            return Ok(result);
        }
        // Use anchored match if :p(N) or :pos(N) is specified,
        // or search-from if :c(N) or :continue(N) is specified
        let captures = if let Some(pos) = anchored_pos {
            self.regex_match_with_captures_at(&pat, &text, pos)
        } else if let Some(pos) = continue_pos {
            self.regex_match_with_captures_from(&pat, &text, pos)
        } else {
            self.regex_match_with_captures(&pat, &text)
        };
        if let Some(mut captures) = captures {
            self.reset_capture_env_vars();
            let from = captures.from as i64;
            let to = captures.to as i64;
            let mtarget = captures.target_or_new(&text);
            // A `make` of an earlier match must not answer this one's `.made`.
            if self.env.get_sym(crate::symbol::wk::made()).is_some() {
                self.env.remove_sym(crate::symbol::wk::made());
            }
            // Reduce-time inline actions (children first) commit per-node `.made`.
            self.reduce_regex_captures_made(&mut captures, Some(&mtarget));
            let match_obj = Value::make_match_object_full_visible(
                from,
                to,
                &captures.positional,
                &captures.named,
                mtarget,
            )
            .with_match_cursor_pos(captures.narrowed_pos());
            // The top level's own `make` (`/a { make 3 }/`), as the smartmatch
            // path attaches it (`smart_match_regex_single.rs`): `.match` and
            // `Regex.ACCEPTS` answered `.made` Nil (#21388, Uni63).
            let match_obj = match self.env.get_sym(crate::symbol::wk::made()).cloned() {
                Some(made) => match_obj
                    .match_with_attrs_keeping_id(vec![("ast", made)])
                    .unwrap_or(match_obj),
                None => match_obj,
            };
            self.publish_match_object(&match_obj);
            Ok(match_obj)
        } else {
            // Propagate any pending quantifier-value error (e.g., from ** {code} quantifiers)
            if let Some(err) = crate::runtime::runtime_init::take_pending_regex_error() {
                return Err(err);
            }
            // A failed match is what `$/` and `$0` answer for from here on.
            self.reset_capture_env_vars();
            self.env.assign_match_var(Value::NIL);
            Ok(Value::NIL)
        }
    }

    /// Set `$/`, `$0`... and `$<name>`... from a Match.
    // Cost: O(c), c = its captures.
    pub(super) fn publish_match_object(&mut self, match_obj: &Value) {
        let list_v = match_obj.match_list();
        if let Some(ValueView::Array(list, _)) = list_v.as_ref().map(Value::view) {
            for (i, v) in list.iter().enumerate() {
                self.env.insert(i.to_string(), v.clone());
            }
        }
        let named_v = match_obj.match_named();
        if let Some(ValueView::Hash(named_hash)) = named_v.as_ref().map(Value::view) {
            for (k, v) in named_hash.iter() {
                self.env.insert(format!("<{}>", k), v.clone());
            }
        }
        self.env.assign_match_var(match_obj.clone());
    }

    /// Resolve :nth argument (Value) into a list of 1-based indices.
    /// Validates that values are positive and monotonically increasing.
    pub(crate) fn resolve_nth_value_indices(
        &mut self,
        val: &Value,
        total_matches: usize,
    ) -> Result<Vec<usize>, RuntimeError> {
        let mut indices = Vec::new();
        match val.view() {
            ValueView::Int(n) => {
                validate_nth_value(n)?;
                indices.push(n as usize);
            }
            // `Inf` is past every match, so like `*` it selects the last
            // one; `-Inf` is before the first (rakudo names it as written).
            ValueView::Num(n) if n.is_infinite() => {
                if n < 0.0 {
                    return Err(RuntimeError::new(
                        "Attempt to retrieve before :1st match -- :nth(-Inf)",
                    ));
                }
                if total_matches >= 1 {
                    indices.push(total_matches);
                }
            }
            ValueView::Num(n) => {
                let i = n as i64;
                validate_nth_value(i)?;
                indices.push(i as usize);
            }
            ValueView::Array(items, _) => {
                // Check if any item is a LazyList (indicates partially-evaluated sequence)
                let has_lazy = items
                    .iter()
                    .any(|v| matches!(v.view(), ValueView::LazyList(_)));
                if has_lazy {
                    // Array contains lazy list items (e.g., from sequence operator
                    // `2, 4 ... *` stored as `[Int(2), LazyList(...)]`).
                    // Collect all non-lazy prefix items and peek into lazy list
                    // to detect the arithmetic step, then generate indices.
                    let mut seed_values: Vec<i64> = Vec::new();
                    let mut lazy_ref: Option<crate::gc::Gc<crate::value::LazyList>> = None;
                    for item in items.iter() {
                        if let ValueView::LazyList(ll) = item.view() {
                            lazy_ref = Some(ll.clone());
                            // Peek at the first cached element to get the next seed
                            if let Some(cached) = ll.cache.lock().unwrap().as_ref() {
                                for cv in cached.iter() {
                                    if let Ok(v) = value_to_nth_int(cv) {
                                        seed_values.push(v);
                                        break;
                                    }
                                }
                            }
                            break;
                        }
                        seed_values.push(value_to_nth_int(item)?);
                    }
                    if seed_values.len() >= 2 {
                        // Arithmetic sequence detected
                        let step = seed_values[1] - seed_values[0];
                        let mut last: i64 = 0;
                        let mut current = seed_values[0];
                        loop {
                            if current <= 0 {
                                return Err(RuntimeError::new(format!(
                                    "Attempt to retrieve before :1st match -- :nth({})",
                                    current
                                )));
                            }
                            if current <= last {
                                return Err(RuntimeError::new(format!(
                                    "Attempt to fetch match #{} after #{}",
                                    current, last
                                )));
                            }
                            if (current as usize) > total_matches {
                                break;
                            }
                            last = current;
                            indices.push(current as usize);
                            current += step;
                        }
                    } else if !seed_values.is_empty() {
                        // Only one seed value — force the lazy list
                        validate_nth_value(seed_values[0])?;
                        indices.push(seed_values[0] as usize);
                        if let Some(ll) = lazy_ref {
                            let forced = self.force_lazy_list(&ll)?;
                            let filtered: Vec<Value> = forced
                                .into_iter()
                                .filter(|v| !matches!(v.view(), ValueView::LazyList(_)))
                                .collect();
                            collect_nth_list_indices(&filtered, total_matches, &mut indices)?;
                        }
                    }
                } else {
                    collect_nth_list_indices(&items, total_matches, &mut indices)?;
                }
            }
            ValueView::Seq(_) | ValueView::Slip(_) => {
                let items = crate::runtime::utils::value_to_list(val);
                let items = &items[..];
                // Check if any item is a LazyList (indicates partially-evaluated sequence)
                let has_lazy = items
                    .iter()
                    .any(|v| matches!(v.view(), ValueView::LazyList(_)));
                if has_lazy {
                    // Array contains lazy list items (e.g., from sequence operator
                    // `2, 4 ... *` stored as `[Int(2), LazyList(...)]`).
                    // Collect all non-lazy prefix items and peek into lazy list
                    // to detect the arithmetic step, then generate indices.
                    let mut seed_values: Vec<i64> = Vec::new();
                    let mut lazy_ref: Option<crate::gc::Gc<crate::value::LazyList>> = None;
                    for item in items.iter() {
                        if let ValueView::LazyList(ll) = item.view() {
                            lazy_ref = Some(ll.clone());
                            // Peek at the first cached element to get the next seed
                            if let Some(cached) = ll.cache.lock().unwrap().as_ref() {
                                for cv in cached.iter() {
                                    if let Ok(v) = value_to_nth_int(cv) {
                                        seed_values.push(v);
                                        break;
                                    }
                                }
                            }
                            break;
                        }
                        seed_values.push(value_to_nth_int(item)?);
                    }
                    if seed_values.len() >= 2 {
                        // Arithmetic sequence detected
                        let step = seed_values[1] - seed_values[0];
                        let mut last: i64 = 0;
                        let mut current = seed_values[0];
                        loop {
                            if current <= 0 {
                                return Err(RuntimeError::new(format!(
                                    "Attempt to retrieve before :1st match -- :nth({})",
                                    current
                                )));
                            }
                            if current <= last {
                                return Err(RuntimeError::new(format!(
                                    "Attempt to fetch match #{} after #{}",
                                    current, last
                                )));
                            }
                            if (current as usize) > total_matches {
                                break;
                            }
                            last = current;
                            indices.push(current as usize);
                            current += step;
                        }
                    } else if !seed_values.is_empty() {
                        // Only one seed value — force the lazy list
                        validate_nth_value(seed_values[0])?;
                        indices.push(seed_values[0] as usize);
                        if let Some(ll) = lazy_ref {
                            let forced = self.force_lazy_list(&ll)?;
                            let filtered: Vec<Value> = forced
                                .into_iter()
                                .filter(|v| !matches!(v.view(), ValueView::LazyList(_)))
                                .collect();
                            collect_nth_list_indices(&filtered, total_matches, &mut indices)?;
                        }
                    }
                } else {
                    collect_nth_list_indices(items, total_matches, &mut indices)?;
                }
            }
            ValueView::Range(start, end) => {
                validate_nth_value(start)?;
                let effective_end = (end as usize).min(total_matches) as i64;
                for i in start..=effective_end {
                    if i > 0 {
                        indices.push(i as usize);
                    }
                }
            }
            ValueView::RangeExcl(start, end) => {
                validate_nth_value(start)?;
                let effective_end = (end as usize).min(total_matches + 1) as i64;
                for i in start..effective_end {
                    if i > 0 && (i as usize) <= total_matches {
                        indices.push(i as usize);
                    }
                }
            }
            // `1^..3` / `1^..^4`: the excluded start is simply the next index.
            ValueView::RangeExclStart(start, end) => {
                validate_nth_value(start + 1)?;
                let effective_end = (end as usize).min(total_matches) as i64;
                for i in (start + 1)..=effective_end {
                    if i > 0 {
                        indices.push(i as usize);
                    }
                }
            }
            ValueView::RangeExclBoth(start, end) => {
                validate_nth_value(start + 1)?;
                let effective_end = (end as usize).min(total_matches + 1) as i64;
                for i in (start + 1)..effective_end {
                    if i > 0 && (i as usize) <= total_matches {
                        indices.push(i as usize);
                    }
                }
            }
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => {
                let s = value_to_nth_int(start)?;
                let actual_start = if excl_start { s + 1 } else { s };
                validate_nth_value(actual_start)?;
                // Check for infinite end
                if matches!(end.as_ref().view(), ValueView::Num(n) if n.is_infinite() && n > 0.0)
                    || matches!(end.as_ref().view(), ValueView::Whatever)
                {
                    for i in actual_start..=(total_matches as i64) {
                        if i > 0 {
                            indices.push(i as usize);
                        }
                    }
                } else {
                    let e = value_to_nth_int(end)?;
                    let actual_end = if excl_end { e - 1 } else { e };
                    for i in actual_start..=actual_end {
                        if i > 0 && (i as usize) <= total_matches {
                            indices.push(i as usize);
                        }
                    }
                }
            }
            ValueView::LazyList(ll) => {
                // Only as far as the matches go: `2,4...*` has no end.
                let forced = self.force_lazy_list_vm_n(&ll, total_matches + 1)?;
                collect_nth_list_indices(&forced, total_matches, &mut indices)?;
            }
            // Bare `*` selects the last match.
            ValueView::Whatever => {
                if total_matches >= 1 {
                    indices.push(total_matches);
                }
            }
            // A WhateverCode (`*-1`, `*-2`, …) is applied to the match count, so
            // `:nth(*-1)` is the second-to-last match. An out-of-range result
            // selects nothing (rather than erroring like a literal `:nth(0)`).
            ValueView::Sub(_) => {
                let result = self.resolve_callable_nth(val, total_matches)?;
                if !crate::runtime::match_nth_callable::callable_nth_out_of_range(&result, total_matches) {
                    return self.resolve_nth_value_indices(&result, total_matches);
                }
            }
            _ => {
                let i = value_to_nth_int(val)?;
                validate_nth_value(i)?;
                indices.push(i as usize);
            }
        }
        Ok(indices)
    }



}

/// The value an adverb such as `:x($r)` or `:nth($n)` was given, out of the
/// container a variable holds it in.
// Cost: O(1).
pub(crate) fn match_adverb_value(value: &Value) -> Value {
    value.deref_container().descalarize().clone()
}

/// Whether an `:nth` argument selects one match: an integer, or `*` (the
/// last match, #21238), rather than a list or range of them.
// Cost: O(1).
pub(crate) fn is_single_nth(val: &Value) -> bool {
    matches!(
        val.view(),
        ValueView::Int(_) | ValueView::Num(_) | ValueView::Whatever
    )
}

/// Collect nth indices from a list of values, validating monotonicity.
fn collect_nth_list_indices(
    items: &[Value],
    total_matches: usize,
    indices: &mut Vec<usize>,
) -> Result<(), RuntimeError> {
    let mut last: i64 = 0;
    for item in items.iter() {
        let i = value_to_nth_int(item)?;
        if i <= 0 {
            return Err(RuntimeError::new(format!(
                "Attempt to retrieve before :1st match -- :nth({})",
                i
            )));
        }
        if i <= last {
            return Err(RuntimeError::new(format!(
                "Attempt to fetch match #{} after #{}",
                i, last
            )));
        }
        // Stop if we've gone past total matches
        if (i as usize) > total_matches {
            break;
        }
        last = i;
        indices.push(i as usize);
    }
    Ok(())
}

fn validate_nth_value(n: i64) -> Result<(), RuntimeError> {
    if n <= 0 {
        return Err(RuntimeError::new(format!(
            "Attempt to retrieve before :1st match -- :nth({})",
            n
        )));
    }
    Ok(())
}

fn value_to_nth_int(val: &Value) -> Result<i64, RuntimeError> {
    match val.view() {
        ValueView::Int(n) => Ok(n),
        ValueView::Num(n) => Ok(n as i64),
        _ => {
            let s = val.to_string_value();
            s.parse::<i64>().map_err(|_| {
                RuntimeError::new(format!("Cannot convert '{}' to integer for :nth", s))
            })
        }
    }
}
