use super::super::*;
use super::regex_casefold::needs_casefold_expansion;
use super::regex_prefilter::regex_scan_positions;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

impl Interpreter {
    /// Write the current (never-restored) values of a `:my`/`:constant`
    /// declarative-prefix lexical straight into the caller's compiled local
    /// slots, the same `pending_local_updates`/`carrier_writes` bookkeeping a
    /// `:let` uses on a successful match — but unconditionally, since `:my`
    /// persists to the enclosing scope regardless of match success (see the
    /// `persist_always` comment in `regex_match_with_captures`).
    fn writeback_persist_always(&mut self, names: &HashSet<String>) {
        for name in names {
            if let Some(v) = self.env.get(name).cloned() {
                if let Some(set) = self.coherence.carrier_writes.as_mut() {
                    set.insert(name.clone());
                }
                self.coherence.pending_local_updates.push((name.clone(), v));
            }
        }
    }


    /// A regex `:my $var = EXPR;` — wherever it appears in the pattern, not
    /// only as a leading declarative-prefix modifier — is documented
    /// (raku-doc/doc/Language/regexes.rakudoc) to scope its variable "within
    /// the regex and beyond": on a successful match, its value must persist
    /// into the caller's enclosing lexical scope, the same way a leading
    /// `:let` does. An embedded (mid-pattern) `:my` is parsed as a
    /// `RegexAtom::VarDecl` and only accumulates into the winning match's
    /// `RegexCaptures.regex_vars` (for `<{ … }>` interpolation and
    /// reduce-time `make` replay within the same match) — nothing writes it
    /// back to the caller afterwards. Do that here: for every name in
    /// `caps.regex_vars` not already handled by the leading-declarator path
    /// (`already_handled`) and not a dynamic `$*x`/`@*x`/`%*x` var (those are
    /// owned by the per-rule dynvar machinery), install it into `self.env`
    /// and log it the same way the `:let` persistence below does, so the
    /// smartmatch/match-operator call site's `writeback_match_locals`
    /// reconciles the caller's compiled local slot.
    pub(super) fn persist_embedded_my_decls(
        &mut self,
        caps: &RegexCaptures,
        already_handled: &HashSet<String>,
    ) {
        for (name, value) in caps.regex_vars() {
            if already_handled.contains(name)
                || super::regex_helpers::is_dynamic_regex_var_key(name)
            {
                continue;
            }
            self.env.insert(name.clone(), value.clone());
            if let Some(set) = self.coherence.carrier_writes.as_mut() {
                set.insert(name.clone());
            }
            self.coherence.pending_local_updates
                .push((name.clone(), value.clone()));
        }
    }

    pub(in crate::runtime) fn regex_match_with_captures_core(
        &mut self,
        pattern: &str,
        text: &str,
    ) -> Option<RegexCaptures> {
        let parsed = self.parse_regex(pattern)?;
        self.regex_match_with_parsed_captures(&parsed, text)
    }

    /// Match a regex value whose source tree may already have been retained by
    /// the parser. This is the value-aware counterpart of
    /// `regex_match_with_captures_core`; it keeps the same matcher and capture
    /// post-processing while allowing the parse boundary to consume the shared
    /// tree directly.
    pub(in crate::runtime) fn regex_match_with_captures_value(
        &mut self,
        regex: &Value,
        text: &str,
    ) -> Option<RegexCaptures> {
        // A refcount bump: this runs on every match attempt.
        let pattern: std::sync::Arc<String> = match regex.view() {
            ValueView::Regex(pattern) => std::sync::Arc::clone(&pattern),
            ValueView::RegexWithAdverbs(adverbs) => std::sync::Arc::clone(&adverbs.pattern),
            _ => return None,
        };
        // The value-aware path is intentionally only a leaf for the static
        // tree slice. Declarative prefixes on source-less values and the
        // anchored single-subrule ranking path have side effects and
        // package-resolution steps that the ordinary string entry point owns;
        // preserve those semantics intact.
        let Some(tree) = regex.regex_source_tree() else {
            return self.regex_match_with_captures(&pattern, text);
        };
        // A tree holding a construct execution never reads (`:constant $x = 1;`,
        // `<?alpha>`, ...) is the tree the pattern had before it was modelled:
        // none. It keeps that path whole, declarative prefix included.
        //
        // The value-aware parse cache is keyed by the source tree, but the
        // legacy parser substitutes outer lexical interpolation while it
        // builds its plan. Keep anchored interpolation on that established
        // path until the tree can carry the lexical cell identity; otherwise
        // the first value can be reused for later loop iterations.
        //
        // All of that is a function of the tree and the pattern, so it is
        // decided once per tree (`regex_value_memo`).
        let facts = super::regex_value_memo::regex_value_facts(regex, tree, &pattern);
        if facts.string_path {
            return self.regex_match_with_captures(&pattern, text);
        }
        let parsed = self.parse_regex_value_with_facts(&pattern, tree, &facts)?;
        let result = self.regex_match_with_parsed_captures(&parsed, text);
        if let Some(caps) = &result {
            self.persist_embedded_my_decls(caps, &HashSet::new());
        }
        result
    }

    pub(super) fn regex_match_with_parsed_captures(
        &mut self,
        parsed: &RegexPattern,
        text: &str,
    ) -> Option<RegexCaptures> {
        let pkg = self.current_package_sym();
        let target = MatchTarget::new(text);
        let _target_scope = super::regex_helpers::MatchTargetScope::enter(target.clone());
        let orig_chars = target.chars();
        // When :m (ignoremark) is set, strip combining marks from both text and
        // pattern literals, match on stripped forms, then map positions back.
        // Every recorded span (including sub-captures) is remapped from the
        // stripped space so captured text derives from the original subject.
        if super::rx::ignoremark_strips_subject(parsed) {
            return self.regex_match_ignoremark_captures(parsed, &target, pkg);
        }

        // When :i (ignorecase) is set and there are characters with multi-char
        // case folds (e.g., 'ß' -> 'ss', 'ﬁ' -> 'fi'), pre-process both text
        // and pattern into case-folded form, match on folded forms, then map
        // positions back to the original text.
        //
        // Important: matches must start and end at "fold boundaries" — positions
        // in folded space that correspond to the start of an original character's
        // fold expansion. This prevents false matches in the middle of a fold
        // (e.g., matching 't' from the expansion of 'ﬆ' -> 'st').
        let var_may_fold = |name: &str| self.interp_var_may_fold(name);
        if parsed.ignore_case && needs_casefold_expansion(orig_chars, parsed, &var_may_fold) {
            return self.regex_match_casefold_captures(parsed, &target, pkg);
        }

        let chars = orig_chars;
        if parsed.anchor_start || super::regex_helpers::take_subparse_anchor() {
            return self
                .regex_match_end_from_caps_in_pkg(parsed, chars, 0, pkg)
                .map(|(end, mut caps)| {
                    caps.finish_span(0, end);
                    caps.set_target(Some(target.clone()));
                    caps
                });
        }
        let starts = regex_scan_positions(self, parsed, chars, 0, pkg);
        let (start, end, mut caps) = self.rx_scan_first(parsed, chars, starts, pkg)?;
        caps.finish_span(start, end);
        caps.set_target(Some(target.clone()));
        Some(caps)
    }


    pub(in crate::runtime) fn regex_match_with_captures(
        &mut self,
        pattern: &str,
        text: &str,
    ) -> Option<RegexCaptures> {
        if let Some(result) = self.match_with_memoized_string_plan(pattern, text) {
            return result;
        }
        if let Some(raw_name) = parse_anchored_single_subrule(pattern) {
            let spec = crate::runtime::regex::regex_resolve::parse_named_regex_lookup_spec(&raw_name);
            let arg_values = if spec.arg_exprs.is_empty() {
                Vec::new()
            } else {
                let default_caps = RegexCaptures::default();
                let values = self.eval_regex_arg_list(&spec.arg_exprs, &default_caps)?;
                self.mark_rw_regex_args(&spec, self.current_package_sym(), values)
            };
            let candidates = self.resolve_named_regex_candidates_in_pkg(
                &spec,
                self.current_package_sym(),
                &arg_values,
            );
            // Use LTM: compute declarative prefix match length for each candidate
            let filtered: Vec<(String, Symbol, Symbol, Option<String>)> = candidates
                .into_iter()
                .filter(|(sub_pat, _, _, _)| *sub_pat != pattern)
                .collect();

            let mut best: Option<RegexCaptures> = None;
            let mut best_sym: Option<String> = None;
            let mut best_prefix_match: usize = 0;
            for (sub_pat, sub_pkg, owner_pkg, sym_key) in filtered {
                // Parse under the subrule's dispatch package: nested char-class
                // references such as URI's `<+unenc-pchar>` resolve in the
                // grammar, even when `URI::Query` invokes its qualified rule.
                let _package_guard = self.enter_package_guarded_sym(sub_pkg);
                let (prefix_match_len, mut caps) =
                    self.with_regex_rule_package_context(Some(owner_pkg), |interp| {
                        // Ranking only: a `None` length ranks last.
                        let prefix_match_len = interp
                            .declarative_prefix_match_len(&sub_pat, text)
                            .0
                            .unwrap_or(0);
                        let caps = interp.regex_match_with_captures(&sub_pat, text);
                        (prefix_match_len, caps)
                    });
                if let Some(caps) = caps.take() {
                    if caps.from != 0 || caps.to != text.chars().count() {
                        continue;
                    }
                    // LTM: prefer longer declarative prefix match;
                    // if equal, prefer longer overall match
                    let better = best.is_none()
                        || prefix_match_len > best_prefix_match
                        || (prefix_match_len == best_prefix_match
                            && caps.to > best.as_ref().unwrap().to);
                    if better {
                        best = Some(caps);
                        best_sym = sym_key;
                        best_prefix_match = prefix_match_len;
                    }
                }
            }
            if let Some(mut best) = best {
                // Store the winning :sym<> variant name
                if best_sym.is_some() {
                    best.set_sym(best_sym.as_deref().map(Symbol::intern));
                }
                // Ensure subcapture exists for the subrule so sym_variant
                // propagates to the child Match object via make_subcap_match
                if !spec.silent {
                    let mut subcap = best.clone();
                    subcap.set_sym(best_sym.as_deref().map(Symbol::intern));
                    best.named
                        .slot_mut(Symbol::intern(&spec.lookup_name))
                        .nodes
                        .push(std::sync::Arc::new(subcap.into_cap_node()));
                }
                return Some(best);
            }
        }

        let (declarators, remaining_pattern) = parse_regex_declarative_prefix(pattern);
        // The rest of the pattern reads a hoisted `:my`/`:let`/`:our` scalar
        // at match time (see `add_runtime_names`), as it would had the
        // declaration stayed in it.
        let hoisted_scalars: Vec<String> = declarators
            .iter()
            .filter(|(decl_name, _)| matches!(decl_name.as_str(), "my" | "let" | "our"))
            .flat_map(|(_, stmt_src)| {
                let decl = stmt_src.split_once('=').map_or(stmt_src.as_str(), |(lhs, _)| lhs);
                super::super::regex_parse_core::scalar_names_in_decl(decl)
            })
            .collect();
        // Every plain `$var` is read where the cursor reaches it: a code block
        // can assign it, and a loop can re-enter an atom written before the
        // block (ADR-12917, direction 2).
        let remaining_pattern = self
            .with_match_time_scalars(&remaining_pattern, hoisted_scalars)
            .into_owned();
        if declarators.is_empty() {
            let result = self.regex_match_with_captures_core(&remaining_pattern, text);
            if let Some(caps) = &result {
                self.persist_embedded_my_decls(caps, &HashSet::new());
            }
            return result;
        }
        // ADR-0009 discipline: a declarative-prefix modifier (`:my`/`:let`/
        // `:temp`/`:constant`/`:state`) evaluates its initializer as real
        // code with a real, env-visible side effect — exactly what LTM
        // measurement must never do (measurement "never executes user
        // code"). This function can be reached from WITHIN a measurement —
        // e.g. a subrule call nested under `declarative_prefix_match_len`/
        // `ltm_prefix_len_at` (the "anchored single subrule" ranking path in
        // `regex_match_with_captures` above calls
        // `declarative_prefix_match_len` on a whole candidate pattern, which
        // may itself start with `:let`). Running the initializer for real
        // there permanently leaks its write: ADR-0022 Slice 5 exposed this
        // by making a subsequent LTM termination inside the remaining
        // pattern return a spurious zero-width "match", which made this
        // function's own `matched` check below skip `:let`'s
        // restore-on-fail. Skip applying the declarators entirely under
        // measurement and measure only what follows — the declarators
        // themselves are zero-width (they consume no input), so this does
        // not change any measured prefix length.
        if super::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get) {
            return self.regex_match_with_captures_core(&remaining_pattern, text);
        }

        let mut restore_always: HashMap<String, Option<Value>> = HashMap::new();
        let mut restore_on_fail: HashMap<String, Option<Value>> = HashMap::new();
        // `:my`/`:constant` are plain declarations, not backtracking-sensitive
        // rebindings: per raku-doc/doc/Language/regexes.rakudoc ("C<:my> helps
        // scoping the C<$c> variable within the regex and beyond"), a `:my`
        // lexical (and its later mutations, e.g. from an embedded `{ ++$c }`
        // block) persists into the caller's enclosing lexical scope
        // UNCONDITIONALLY — regardless of whether the overall match succeeds
        // or fails (verified against real raku: `/:my $c = 42; a/` against a
        // non-matching string still leaves `$c == 42` outside). This is unlike
        // `:let` (restore-on-fail, persist-on-success) and unlike `:temp`
        // (always restored at the end of the match). Track their names
        // separately so they are never restored and always written back.
        let mut persist_always: HashSet<String> = HashSet::new();
        // A `:my token t { … }` declares into the enclosing lexical scope, like a
        // statement-level `my token`: it stays registered after the match and is
        // dropped by the block-scope restore when that scope exits (#10267).
        for (decl_name, stmt_src) in declarators {
            // A grammar rule frame has already initialized its own dynamic
            // declaration before this leading prefix is resolved. Do not run
            // the initializer a second time here; the frame's VarDecl path
            // records the value in the rule capture instead.
            if matches!(decl_name.as_str(), "my" | "our" | "temp")
                && crate::runtime::methods_grammar::dynamic_decl_var_key(&stmt_src)
                    .and_then(|key| crate::runtime::methods_grammar::grammar_dynvar_env_keys(&key).into_iter().next())
                    .is_some_and(|key| super::regex_helpers::grammar_dynvar_scope_active(&key))
            {
                continue;
            }
            let before_env = self.env.clone();
            let mut handled_state_postfix = false;
            let mut handled_direct_assign = false;
            if decl_name == "state" {
                let state_src = stmt_src.trim_start_matches("state").trim();
                if let Some(name) = state_src
                    .strip_prefix('$')
                    .and_then(|s| s.strip_suffix("++"))
                    .map(str::trim)
                {
                    let cur = self.env.get(name).and_then(Value::as_int).unwrap_or(0);
                    self.env.insert(name.to_string(), Value::int(cur + 1));
                    handled_state_postfix = true;
                } else if let Some(name) = state_src
                    .strip_prefix('$')
                    .and_then(|s| s.strip_suffix("--"))
                    .map(str::trim)
                {
                    let cur = self.env.get(name).and_then(Value::as_int).unwrap_or(0);
                    self.env.insert(name.to_string(), Value::int(cur - 1));
                    handled_state_postfix = true;
                }
            }
            if !handled_state_postfix && (decl_name == "temp" || decl_name == "let") {
                let assign_src = if decl_name == "temp" {
                    stmt_src.trim_start_matches("temp").trim()
                } else {
                    stmt_src.trim_start_matches("let").trim()
                };
                if let Some((lhs, rhs)) = assign_src.split_once('=') {
                    let lhs = lhs.trim();
                    if let Some(name) = lhs.strip_prefix('$').map(str::trim) {
                        let caps = RegexCaptures::default();
                        if let Some(value) = self.eval_regex_expr_value(rhs.trim(), &caps) {
                            self.env.insert(name.to_string(), value);
                            handled_direct_assign = true;
                        }
                    }
                }
            }
            if !handled_state_postfix && !handled_direct_assign {
                let eval_src = stmt_src.clone();
                let Some((stmts, id)) = self.parse_regex_code_cached_with_id(&eval_src) else {
                    self.writeback_persist_always(&persist_always);
                    self.restore_env_entries(restore_always);
                    self.restore_env_entries(restore_on_fail);
                    return None;
                };
                if self.eval_block_value_cached(&stmts, id).is_err() {
                    self.writeback_persist_always(&persist_always);
                    self.restore_env_entries(restore_always);
                    self.restore_env_entries(restore_on_fail);
                    return None;
                }
            }

            let mut changed = HashSet::new();
            for key in before_env.keys() {
                if before_env.get_sym(*key) != self.env.get_sym(*key) {
                    changed.insert(key.resolve());
                }
            }
            for key in self.env.keys() {
                if !before_env.contains_key_sym(*key) {
                    changed.insert(key.resolve());
                }
            }
            if matches!(decl_name.as_str(), "my" | "constant") {
                for key in changed {
                    persist_always.insert(key);
                }
            } else if decl_name == "temp" {
                for key in changed {
                    restore_always
                        .entry(key.clone())
                        .or_insert_with(|| before_env.get(&key).cloned());
                }
            } else if decl_name == "let" {
                for key in changed {
                    restore_on_fail
                        .entry(key.clone())
                        .or_insert_with(|| before_env.get(&key).cloned());
                }
            }
        }

        let mut result = self.regex_match_with_captures_core(&remaining_pattern, text);
        let matched = result.is_some();
        // A declarative `:my`/`:let` lexical is hoisted out of the pattern and
        // evaluated into `env` above, so an inline `{ … }` block reads it straight
        // from there. A `make`-bearing block does not run inline — it is replayed
        // on the reduce walk, which happens after this function has restored `env`
        // below. Carry the values on the captures so the replay can reinstall them
        // (`install_ctx_regex_vars`); without this `/ :my $c = 1; … { make $c } /`
        // reduces with `$c` unset.
        if let Some(caps) = result.as_mut() {
            for name in restore_always
                .keys()
                .chain(restore_on_fail.keys())
                .chain(persist_always.iter())
            {
                // A `:my $*x` is a DYNAMIC variable, not a regex lexical: the
                // per-rule dynvar machinery (`install_fresh_rule_dynvars`) owns it
                // and deliberately leaves it installed for the action walk. Only
                // the plain lexicals belong here.
                if super::regex_helpers::is_dynamic_regex_var_key(name)
                    || caps.regex_vars().contains_key(name)
                {
                    continue;
                }
                if let Some(v) = self.env.get(name).cloned() {
                    caps.regex_vars_mut().insert(name.clone(), v);
                }
            }
        }
        let leading_declarator_names: HashSet<String> = restore_always
            .keys()
            .chain(restore_on_fail.keys())
            .chain(persist_always.iter())
            .cloned()
            .collect();
        self.restore_env_entries(restore_always);
        if !matched {
            self.restore_env_entries(restore_on_fail);
            // A `:my`/`:constant` lexical is a plain declaration, not a
            // backtracking-sensitive rebinding: it persists to the caller's
            // scope even when the overall match ultimately fails (see the
            // `persist_always` comment above).
            self.writeback_persist_always(&persist_always);
        } else {
            // Slice F (regex carrier): a `:let $x = ...` declarative modifier that
            // survives a successful match, and a `:my`/`:constant` declaration
            // (always), wrote a caller lexical straight into `env` (the
            // `restore_on_fail` keys are the `:let` names, `persist_always` the
            // `:my`/`:constant` names), bypassing `set_env_with_main_alias` and
            // the VM's slot write-through. Log each persisted name (+ carrier) so
            // the smartmatch site reconciles the caller's compiled local slot via
            // `writeback_match_locals`, without relying on the reverse
            // `sync_locals_from_env` pull. Logging a superset is safe — the
            // writeback filters by the caller's slots.
            let persisted: Vec<String> = restore_on_fail
                .keys()
                .cloned()
                .chain(persist_always.iter().cloned())
                .collect();
            for name in persisted {
                if let Some(v) = self.env.get(&name).cloned() {
                    if let Some(set) = self.coherence.carrier_writes.as_mut() {
                        set.insert(name.clone());
                    }
                    self.coherence.pending_local_updates.push((name, v));
                }
            }
            // A `:my $var = EXPR;` that appears AFTER this leading declarative
            // prefix (an embedded `RegexAtom::VarDecl` mid-pattern, not one of
            // the `declarators` handled above) is not covered by the loop
            // above — persist those too, skipping the leading-declarator names
            // already handled either way (`restore_always`/`restore_on_fail`).
            if let Some(caps) = &result {
                self.persist_embedded_my_decls(caps, &leading_declarator_names);
            }
        }
        result
    }
}

pub(super) fn parse_regex_declarative_prefix(pattern: &str) -> (Vec<(String, String)>, String) {
    let mut decls = Vec::new();
    let mut rest = pattern;
    let mut preserved_adverbs: Vec<String> = Vec::new();
    loop {
        let trimmed = rest.trim_start();
        rest = trimmed;
        let Some(after_colon) = rest.strip_prefix(':') else {
            break;
        };
        // `:!i`, `:1i`: a negation or a number before the name.
        let name_start = after_colon
            .find(|c: char| !(c.is_ascii_digit() || c == '!'))
            .unwrap_or(after_colon.len());
        let name_len = after_colon[name_start..]
            .find(|c: char| !(c.is_ascii_alphanumeric() || c == '_' || c == '-'))
            .unwrap_or(after_colon.len() - name_start);
        if name_len == 0 {
            break;
        }
        let name_end = name_start + name_len;
        if !matches!(
            &after_colon[name_start..name_end],
            "ratchet" | "ignorecase" | "ignoremark" | "sigspace" | "i" | "m" | "s" | "r" | "x"
        ) {
            break;
        }
        // `:i(1)`: the number belongs to the adverb. A negated adverb and one
        // with a number in front take none, so the group is the next atom.
        let after_name = &after_colon[name_end..];
        let arg_len = after_name
            .strip_prefix('(')
            .filter(|_| name_start == 0)
            .and_then(|arg| {
                let digits = arg.bytes().take_while(u8::is_ascii_digit).count();
                (digits > 0 && arg[digits..].starts_with(')')).then_some(digits + 2)
            })
            .unwrap_or(0);
        preserved_adverbs.push(format!(":{}", &after_colon[..name_end + arg_len]));
        rest = &after_name[arg_len..];
    }
    loop {
        let trimmed = rest.trim_start();
        rest = trimmed;
        let Some(after_colon) = rest.strip_prefix(':') else {
            break;
        };
        let name_len = after_colon
            .find(|c: char| !(c.is_ascii_alphanumeric() || c == '_' || c == '-'))
            .unwrap_or(after_colon.len());
        if name_len == 0 {
            break;
        }
        let decl_name = &after_colon[..name_len];
        if !matches!(
            decl_name,
            "my" | "our" | "state" | "constant" | "temp" | "let"
        ) {
            break;
        }
        let after_name = &after_colon[name_len..];
        let body = after_name.trim_start();
        let scoped_token_decl = matches!(decl_name, "my" | "our" | "state")
            && (body.starts_with("token ")
                || body.starts_with("regex ")
                || body.starts_with("rule "));
        let (stmt_text, consumed_len) = if scoped_token_decl {
            let Some(open_idx) = body.find('{') else {
                break;
            };
            let Some(close_idx) = crate::runtime::regex::regex_interpolate::find_matching_brace_end(body, open_idx) else {
                break;
            };
            let mut end_idx = close_idx + 1;
            if body[end_idx..].starts_with(';') {
                end_idx += 1;
            }
            (
                format!("{decl_name} {}", body[..end_idx].trim()),
                (rest.len() - after_name.len()) + (after_name.len() - body.len()) + end_idx,
            )
        } else {
            let Some(semi_idx) = crate::runtime::regex::regex_interpolate::find_top_level_semicolon(body) else {
                break;
            };
            (
                format!("{decl_name} {}", body[..semi_idx].trim()),
                (rest.len() - after_name.len())
                    + (after_name.len() - body.len())
                    + semi_idx
                    + 1,
            )
        };
        decls.push((decl_name.to_string(), stmt_text));
        rest = &rest[consumed_len..];
    }
    let mut remaining = String::new();
    if !preserved_adverbs.is_empty() {
        remaining.push_str(&preserved_adverbs.join(" "));
        if !rest.trim_start().is_empty() {
            remaining.push(' ');
        }
    }
    remaining.push_str(rest.trim_start());
    (decls, remaining)
}

pub(super) fn parse_anchored_single_subrule(pattern: &str) -> Option<String> {
    // The shape is `^ <name> $`: reject anything else before building the
    // whitespace-free copy, as this runs on every match.
    let trimmed = pattern.trim();
    if !trimmed.starts_with('^') || !trimmed.ends_with('$') {
        return None;
    }
    let compact: String = pattern.chars().filter(|c| !c.is_whitespace()).collect();
    let inner = compact.strip_prefix("^<")?.strip_suffix(">$")?;
    if inner.is_empty()
        // `<+:L +:N>` and `<-:L>` are character classes, not subrules (#23455).
        || inner.starts_with(['+', '-'])
        || inner.contains('<')
        || inner.contains('>')
        || crate::qualified::is_qualified(crate::symbol::Symbol::intern(inner))
    {
        return None;
    }
    Some(inner.to_string())
}
