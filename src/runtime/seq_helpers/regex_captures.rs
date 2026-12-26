use crate::value::StmtConstantExt;
use super::super::*;
use crate::value::ValueMap;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

/// `$/` and the capture variables of the running scope, saved by
/// [`Interpreter::save_match_state`].
pub(crate) struct SavedMatchState {
    slash: crate::env::routine_owned::SavedMatchVar,
    captures: Vec<(Symbol, Value)>,
}

impl Interpreter {
    /// Save `$/`, `$0`, `$<name>` and their like as they are now.
    // Cost: O(c * d), c = capture-shaped names the program ever interned,
    // d = env tiers.
    pub(crate) fn save_match_state(&self) -> SavedMatchState {
        let mut captures = Vec::new();
        let mut keep = |key: Symbol| {
            if let Some(value) = self.env.get_sym(key) {
                captures.push((key, value.clone()));
            }
        };
        crate::symbol::for_each_numeric_capture_symbol(&mut keep);
        crate::symbol::for_each_angle_capture_symbol(&mut keep);
        SavedMatchState {
            slash: self.env.save_match_var(),
            captures,
        }
    }

    /// Put back what [`Self::save_match_state`] saved.
    // Cost: as `save_match_state`.
    pub(crate) fn restore_match_state(&mut self, saved: SavedMatchState) {
        self.env.restore_match_var(saved.slash);
        self.reset_capture_env_vars();
        for (key, value) in saved.captures {
            self.env.insert_sym(key, value);
        }
    }

    /// Reset capture env vars left over from a previous match: numeric keys
    /// (`0`, `1`, ...) are set to Nil (`$0` is a plain env `Var` read with no
    /// fallback), and named-capture keys (`<name>`) are REMOVED so `$<name>`
    /// (`OpCode::GetCaptureVar`) falls through to the current `$/` AT-KEY
    /// lookup instead of seeing a stale entry. Removal, not Nil-ing, is
    /// load-bearing: a present-but-Nil entry would shadow the local-slot
    /// `$/` fallback action methods rely on (`t/capture-var-topic-slot.t`).
    pub(crate) fn reset_capture_env_vars(&mut self) {
        // A routine executes in a scoped env overlay. Capture vars inherited
        // from its caller therefore are not in `keys()` (which deliberately
        // exposes this frame's overlay only), but they must still be shadowed
        // here. Removing an inherited named capture records an overlay
        // tombstone, so it cannot reach the caller when this frame is dropped.
        //
        // Which keys those are is answered from the symbol table's
        // capture-shape registry rather than by scanning the visible env: the
        // registry is a superset of the capture keys any env can hold (a key
        // must be interned before it can be a key), so probing each of its
        // entries is O(capture names) -- a handful -- instead of O(env) with a
        // `String` allocation per key, which was 40% of `bench-string`.
        //
        // Only the keys this env actually holds are collected, under the
        // registry's read lock, and the env is mutated after it is released.
        // Copying the whole registry instead cost two `Vec` allocations and
        // copies on every match attempt, to find -- in the common case of a
        // regex with no captures in scope -- nothing to clear.
        // `contains_key_sym` interns nothing, as `for_each_capture_shaped_symbol`
        // requires.
        let mut numeric = Vec::new();
        crate::symbol::for_each_numeric_capture_symbol(|key| {
            if self.env.contains_key_sym(key) {
                numeric.push(key);
            }
        });
        let mut angle = Vec::new();
        crate::symbol::for_each_angle_capture_symbol(|key| {
            if self.env.contains_key_sym(key) {
                angle.push(key);
            }
        });
        for key in numeric {
            self.env.insert_sym(key, Value::NIL);
        }
        for key in angle {
            self.env.remove_sym(key);
        }
    }

    /// Clear `$/` and all numeric capture variables (`$0`, `$1`, ...) after a failed match.
    pub(in crate::runtime) fn clear_match_state(&mut self) {
        // Symbol-keyed: this runs on every *failed* match, so a by-name insert
        // puts an intern of the literal `/` on the per-match path (#8269).
        self.env.assign_match_var(Value::NIL);
        self.reset_capture_env_vars();
    }

    /// Clear match state after a failed *multi-match* (`:g` / `:ov` / `:ex`).
    /// Those adverbs make the match return a `List` of `Match`es, so a failure
    /// leaves `$/` an **empty List**, not `Nil` — `+@$/` must be 0. (A plain
    /// match returns a single `Match`, so its failure leaves `Nil`, which is
    /// what `clear_match_state` does.)
    pub(in crate::runtime) fn clear_multi_match_state(&mut self) {
        self.clear_match_state();
        self.env.assign_match_var(
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(Vec::new())),
                crate::value::ArrayKind::List,
            ),
        );
    }

    pub(in crate::runtime) fn apply_single_regex_captures(&mut self, captures: &RegexCaptures) {
        // `.from`/`.to` convert their code-point offsets into grapheme indices
        // through the Match's `.orig`, so every Match built here carries it.
        let orig: Option<Value> = captures
            .target()
            .map(|target| Value::str_arc(target.text().clone()));
        let make_capture_match = |capture: &str, from: usize, to: usize| {
            let mut attrs = ValueMap::default();
            if let Some(orig) = &orig {
                attrs.insert("orig".to_string(), orig.clone());
            }
            attrs.insert("str".to_string(), Value::str(capture.to_string()));
            attrs.insert("from".to_string(), Value::int(from as i64));
            attrs.insert("to".to_string(), Value::int(to as i64));
            attrs.insert("list".to_string(), Value::array(Vec::new()));
            attrs.insert(
                "named".to_string(),
                Value::hash_bare_values(ValueMap::default()),
            );
            Value::make_instance(crate::sym!("Match"), attrs)
        };

        let mut attrs = ValueMap::default();
        if let Some(orig) = &orig {
            attrs.insert("orig".to_string(), orig.clone());
        }
        attrs.insert("str".to_string(), Value::str(captures.matched_text()));
        attrs.insert("from".to_string(), Value::int(captures.from as i64));
        attrs.insert("to".to_string(), Value::int(captures.to as i64));
        let positional: Vec<Value> = captures
            .positional
            .iter()
            .map(|slot| make_capture_match(&captures.slot_text(slot), slot.from, slot.to))
            .collect();
        attrs.insert("list".to_string(), Value::array(positional));
        let mut named = ValueMap::default();
        for (k, v) in &captures.named {
            if k.starts_with(crate::runtime::SILENT_ACTION_MARKER_PREFIX) {
                continue;
            }
            let vals: Vec<Value> = v
                .nodes
                .iter()
                .map(|n| make_capture_match(&captures.span_text(n.from, n.to), n.from, n.to))
                .collect();
            if vals.len() == 1 && !v.quantified {
                named.insert(k.resolve(), vals[0].clone());
            } else {
                named.insert(k.resolve(), Value::array(vals));
            }
        }
        // Add hash captures from %<name>=(...) aliasing
        for (hash_name, entries) in captures.hash_captures() {
            let mut hash_map: ValueMap = ValueMap::default();
            for (key, value) in entries {
                let val: Value = match value {
                    Some(v) => Value::str(v.clone()),
                    None => Value::NIL,
                };
                hash_map.insert(key.clone(), val);
            }
            named.insert(hash_name.clone(), Value::hash_bare_values(hash_map));
        }
        attrs.insert("named".to_string(), Value::hash_bare_values(named));
        let match_obj = Value::make_instance(crate::sym!("Match"), attrs);
        self.env.assign_match_var(match_obj.clone());

        // Reset stale numeric/named captures before applying new ones.
        self.reset_capture_env_vars();

        self.env
            .insert_sym(crate::symbol::wk::capture_index(0), Value::NIL);
        // Set named capture env vars from the match object's named hash
        let named_v = match_obj.match_named();
        if let Some(ValueView::Hash(named_hash)) = named_v.as_ref().map(Value::view) {
            for (k, v) in named_hash.iter() {
                self.env.insert(format!("<{}>", k), v.clone());
            }
        }
    }

    /// Select non-overlapping matches from all matches (for :g/global).
    /// Takes the longest match at each position, then greedily selects
    /// matches that don't overlap with previously selected ones.
    pub(in crate::runtime) fn select_non_overlapping_matches(
        &self,
        all: Vec<RegexCaptures>,
    ) -> Vec<RegexCaptures> {
        if all.is_empty() {
            return Vec::new();
        }
        // First, pick the longest match at each starting position
        let mut best_by_start: std::collections::BTreeMap<usize, RegexCaptures> =
            std::collections::BTreeMap::new();
        for capture in all {
            let key = capture.from;
            match best_by_start.get(&key) {
                Some(existing) if capture.to <= existing.to => {}
                _ => {
                    best_by_start.insert(key, capture);
                }
            }
        }
        // Then greedily select non-overlapping: skip if starts before previous end
        let mut result = Vec::new();
        let mut last_end = 0usize;
        for (_, capture) in best_by_start {
            if capture.from >= last_end {
                last_end = capture.to;
                result.push(capture);
            }
        }
        result
    }

    /// Parse :x(...) style repeat bounds.
    /// Returns (min_required, max_to_return). `max_to_return = None` means unbounded.
    /// The `:x` adverb to `.match` / `s///` must be a `Numeric` (which covers
    /// `Int`, `Bool`, the numeric allomorphs, `Rat` and `Num`), a `Range`, or
    /// `*`. Anything else — notably a plain `Str`, which is *not* `Numeric`
    /// even when it spells a number — is an `X::Str::Match::x` error, exactly
    /// as Rakudo reports it (`:x("2")` is rejected while `:x(<2>)` is not).
    pub(crate) fn is_valid_match_x_arg(value: &Value) -> bool {
        // A numeric allomorph (`<2>`) is a `Mixin` wrapping the numeric value;
        // it is `Numeric`, so it is accepted while the bare `Str` "2" is not.
        if let ValueView::Mixin(inner, _) = value.view() {
            return Self::is_valid_match_x_arg(inner.as_ref());
        }
        matches!(
            value.view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Bool(_)
                | ValueView::Num(_)
                | ValueView::Rat(_, _)
                | ValueView::BigRat(_, _)
                | ValueView::FatRat(_, _)
                | ValueView::Whatever
                | ValueView::Range(_, _)
                | ValueView::RangeExcl(_, _)
                | ValueView::RangeExclStart(_, _)
                | ValueView::RangeExclBoth(_, _)
                | ValueView::GenericRange { .. }
        )
    }


    /// `X::Str::Subst::Adverb`: `Str.subst` given `:ov` / `:ex` (`name`),
    /// with the value it got (#18897).
    // Cost: O(1).
    pub(in crate::runtime) fn str_subst_adverb_error(name: &str, got: &Value) -> RuntimeError {
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("name".to_string(), Value::str(name.to_string()));
        attrs.insert("got".to_string(), got.clone());
        let message = format!(
            "Cannot use :{name} adverb in Str.subst, got {}",
            got.to_string_value()
        );
        attrs.insert("message".to_string(), Value::str(message));
        RuntimeError::from_exception_value(Value::make_instance(
            crate::sym!("X::Str::Subst::Adverb"),
            attrs,
        ))
    }

    /// Build the X::Str::Match::x error for an invalid `:x` adverb value.
    pub(in crate::runtime) fn str_match_x_error(got: &Value) -> RuntimeError {
        RuntimeError::from_exception_value(str_match_x_exception(got))
    }

    /// `Str.match` *returns* a `Failure` for an invalid `:x` (it does not throw
    /// eagerly), so `my $r = "ab".match("a", :x<z>)` yields a `Failure` and only
    /// blows up when the result is used. `.subst` throws instead.
    pub(in crate::runtime) fn str_match_x_failure(got: &Value) -> Value {
        let mut failure_attrs = std::collections::HashMap::new();
        failure_attrs.insert("exception".to_string(), str_match_x_exception(got));
        failure_attrs.insert("handled".to_string(), Value::FALSE);
        Value::make_instance(crate::sym!("Failure"), failure_attrs)
    }

    pub(crate) fn parse_match_repeat_bounds(
        value: &Value,
    ) -> Option<(usize, Option<usize>)> {
        fn parse_non_negative_int(v: &Value) -> Option<i64> {
            match v.view() {
                // Numeric allomorph (`<2>`): read the numeric value it wraps.
                ValueView::Mixin(inner, _) => parse_non_negative_int(inner.as_ref()),
                ValueView::Int(i) => Some(i.max(0)),
                ValueView::Bool(b) => Some(i64::from(b)),
                // A fractional bound truncates toward zero, like Rakudo's `.Int`
                // coercion of the adverb (`:x(1.5)` selects exactly one match).
                ValueView::Num(n) if n.is_finite() => Some((n as i64).max(0)),
                ValueView::Rat(n, d) | ValueView::FatRat(n, d) if d != 0 => Some((n / d).max(0)),
                ValueView::Str(s) => s.trim().parse::<i64>().ok().map(|i| i.max(0)),
                ValueView::Whatever => Some(i64::MAX),
                _ => None,
            }
        }

        fn adjust_range_bounds(
            start: i64,
            end: i64,
            excl_start: bool,
            excl_end: bool,
        ) -> Option<(usize, Option<usize>)> {
            let mut min = start;
            let mut max = end;
            if excl_start {
                min = min.saturating_add(1);
            }
            if excl_end && max != i64::MAX {
                max = max.saturating_sub(1);
            }
            min = min.max(0);
            if max != i64::MAX {
                max = max.max(0);
                if max < min {
                    return None;
                }
                Some((min as usize, Some(max as usize)))
            } else {
                Some((min as usize, None))
            }
        }

        match value.view() {
            ValueView::Range(start, end) => adjust_range_bounds(start, end, false, false),
            ValueView::RangeExcl(start, end) => adjust_range_bounds(start, end, false, true),
            ValueView::RangeExclStart(start, end) => adjust_range_bounds(start, end, true, false),
            ValueView::RangeExclBoth(start, end) => adjust_range_bounds(start, end, true, true),
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => {
                let min = parse_non_negative_int(start.as_ref())?;
                let max = parse_non_negative_int(end.as_ref())?;
                adjust_range_bounds(min, max, excl_start, excl_end)
            }
            _ => {
                let n = parse_non_negative_int(value)?;
                if n == i64::MAX {
                    Some((0, None))
                } else {
                    Some((n as usize, Some(n as usize)))
                }
            }
        }
    }

    /// Apply :x bounds to already-ordered matches.
    pub(in crate::runtime) fn select_matches_by_repeat_bounds(
        matches: Vec<RegexCaptures>,
        min_required: usize,
        max_to_return: Option<usize>,
    ) -> Option<Vec<RegexCaptures>> {
        if matches.len() < min_required {
            return None;
        }
        let take_n = max_to_return.unwrap_or(matches.len()).min(matches.len());
        Some(matches.into_iter().take(take_n).collect())
    }

    /// Apply multiple regex captures (for :g, :ov, :ex) -- set $/ to list of Match objects.
    pub(in crate::runtime) fn apply_multi_regex_captures(
        &mut self,
        selected: &[RegexCaptures],
        orig: &str,
    ) {
        let slash_list = selected
            .iter()
            .map(|c| {
                // Use the full builder so quantified / nested positional captures
                // (e.g. `(\d) ** 4 % '.'` folding group 0 into a 4-element list)
                // survive into each `m:g` match object, matching the single-match
                // path. The short builder dropped `positional_quantified` etc.,
                // collapsing `$m[0]` to a bare string.
                //
                // `orig` is the whole subject string so each match's `.orig`
                // (and nested captures' `.orig`) reports the source text, matching
                // the single-match path and `.match(:g)` — the `~~ m:g/.../` path
                // previously passed `None`, leaving `.orig` empty.
                Value::make_match_object_full(
                    c.from as i64,
                    c.to as i64,
                    &c.positional,
                    &c.named,
                    c.target_or_new(orig),
                )
                .with_match_cursor_pos(c.narrowed_pos())
            })
            .collect::<Vec<_>>();
        self.reset_capture_env_vars();
        // `$/` is now a List of Matches, and `$N` is `$/[N]` -- the N-th MATCH,
        // not the first match's N-th capture (`"a1b2" ~~ m:g/(\d)/` makes `$1`
        // the whole second match `｢2｣`). No digit key may shadow that: a
        // missing one reads through to `$/[N]` (`bound_slash_positional`),
        // while one left `Nil` by the reset above -- or by an earlier match
        // that did have captures -- would answer `Nil`.
        let (numeric_keys, _) = crate::symbol::capture_shaped_symbols();
        for key in numeric_keys {
            if self.env.contains_key_sym(key) {
                self.env.remove_sym(key);
            }
        }
        // One item, as `assign_match_var` stores a list.
        self.env.insert(
            "/".to_string(),
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(slash_list)),
                crate::value::ArrayKind::ItemList,
            ),
        );
    }

    /// Where a bare `:p` / `:c` goes on: `$/.to`, which for the list a `:g`
    /// match leaves is that of its last match.
    // Cost: O(1).
    pub(in crate::runtime) fn get_match_to_position(&self) -> usize {
        let Some(slash) = self.env.get("/").map(Value::deref_container) else {
            return 0;
        };
        slash
            .match_to()
            .or_else(|| slash.as_list_items()?.last()?.deref_container().match_to())
            .map_or(0, |to| to as usize)
    }

    /// Extract the regex value from a named token/regex definition.
    /// Returns `Some(value)` if the token body contains a single regex literal.
    /// The value may carry the declaration's source tree alongside its
    /// compatibility spelling.
    pub(in crate::runtime) fn extract_token_regex_value(&self, name: &str) -> Option<Value> {
        let defs = self.code_variable_token_defs(name)?;
        let def = defs.first()?;
        let effective: Vec<_> = def
            .body
            .iter()
            .filter(|s| !matches!(s, Stmt::SetLine(..)))
            .collect();
        if effective.len() == 1
            && let Some(lit) = effective[0].expr_constant()
            && matches!(lit.view(), ValueView::Regex(_))
        {
            // A lexical rule of the declaring body that the pattern calls is
            // out of reach where the value is matched: name it by its body.
            // Its `<sym>` is what the declaration's name says.
            let value = match lit.view() {
                ValueView::Regex(pattern) => {
                    let bound = Self::instantiate_token_pattern(def, &pattern);
                    (bound != pattern.as_str()).then_some(bound)
                }
                _ => None,
            }
            .map_or_else(
                || lit.clone(),
                |bound| {
                    Value::regex_closure(
                        std::sync::Arc::new(bound),
                        lit.regex_closure_scope(),
                        lit.regex_signature(),
                        None,
                        lit.regex_captured_topic(),
                        lit.regex_declared_source_arc(),
                    )
                },
            );
            // The declaration's parameters ride on the captured value, which
            // a call outliving the declaring scope binds (a module's
            // exported `my token fuzzy(*@words)`).
            if !def.param_defs.is_empty()
                && let Some(signed) = value.with_regex_signature(&def.param_defs)
            {
                return Some(signed);
            }
            return Some(value);
        }
        None
    }

    /// Extract the regex pattern string from a named token/regex definition.
    /// This compatibility helper is retained for matcher entry points that
    /// have not migrated to the value-aware source-tree path yet.
    pub(in crate::runtime) fn extract_token_regex_pattern(&self, name: &str) -> Option<String> {
        let value = self.extract_token_regex_value(name)?;
        Self::regex_pattern_of_value(&value)
    }

    /// [`Self::extract_token_regex_pattern`]'s value-in-hand half: pull the
    /// pattern string out of a regex `Value` directly, without any
    /// `token_defs` name lookup. Used by matcher entry points to prefer a
    /// `Routine` value's own `captured_regex` (#8680) over re-resolving its
    /// name against whatever declaration currently holds that registry key.
    pub(in crate::runtime) fn regex_pattern_of_value(value: &Value) -> Option<String> {
        match value.view() {
            ValueView::Regex(pattern) => Some(pattern.to_string()),
            _ => None,
        }
    }

    /// A named regex/token passed as a VALUE normalized to a `Regex` value built
    /// from its source, as `<$var>` and the `.match`/`.subst`/`.comb` family
    /// need; a regex with roles mixed in is the regex under them, and any
    /// other value is returned unchanged.
    // Cost: as `named_regex_routine_pattern` for a regex routine; O(1) otherwise.
    pub(in crate::runtime) fn regex_routine_as_regex_value(&self, value: Value) -> Value {
        let value = value.without_regex_roles();
        match self.named_regex_routine_pattern(&value) {
            Some(p) => Value::regex(p),
            None => value,
        }
    }

    /// The regex source behind a named regex/token passed as a VALUE
    /// (`&Named`, or a hash/array slot holding it): a `Routine` with
    /// `is_regex`. Prefers the reference's own captured identity (#8680) over
    /// a by-name lookup, which would resolve to whatever declaration is
    /// CURRENTLY registered under the short name. `None` for any other value
    /// (or an unresolvable name), so a caller keeps the value it was given.
    // Cost: O(1) lookups plus the O(p) clone of the pattern, p = pattern length.
    pub(in crate::runtime) fn named_regex_routine_pattern(
        &self,
        value: &Value,
    ) -> Option<String> {
        let ValueView::Routine {
            is_regex: true,
            name,
            package,
            captured_regex,
        } = value.view()
        else {
            return None;
        };
        captured_regex
            .and_then(|v| Self::regex_pattern_of_value(v))
            .or_else(|| {
                let qualified = crate::qualified::qualified_text(package.resolve(), name.resolve())
                    .as_str()
                    .to_string();
                self.extract_token_regex_pattern(&qualified)
                    .or_else(|| self.extract_token_regex_pattern(name.as_str()))
            })
    }
}

/// Build the `X::Str::Match::x` exception value for an invalid `:x` adverb.
/// Rakudo's message always names `Str.match`, even when the adverb reached
/// it through `.subst`/`s///`.
pub(in crate::runtime) fn str_match_x_exception(got: &Value) -> Value {
    let type_name = crate::value::types::what_type_name(got);
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("got".to_string(), got.clone());
    let message = format!(
        "in Str.match, got invalid value of type {} for :x, must be Int or Range",
        type_name
    );
    attrs.insert("message".to_string(), Value::str(message));
    Value::make_instance(crate::sym!("X::Str::Match::x"), attrs)
}
