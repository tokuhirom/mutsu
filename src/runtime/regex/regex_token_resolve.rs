use super::super::*;
use super::regex_helpers::NamedRegexLookupSpec;
use super::regex_multi_dispatch::MultiVerdict;
use super::regex_token_candidates::TokenCandidates;
use crate::symbol::Symbol;

/// A resolved-and-parsed subrule candidate: (parsed pattern, dispatch package,
/// declaration package, `:sym<...>` key for proto candidates).
/// Both packages are interned: a candidate is resolved once and then carried
/// to every match position, where the old `String` was cloned per use and
/// re-interned to be compared
/// ([#7576](https://github.com/tokuhirom/mutsu/issues/7576)).
pub(in crate::runtime::regex) type ParsedTokenCandidate =
    (std::sync::Arc<RegexPattern>, Symbol, Symbol, Option<String>);

/// Cache slot: the `TOKEN_DEFS_GEN` the entry was built under + the candidates.
type CachedCandidates = (u64, std::sync::Arc<TokenCandidates>);

/// A raw candidate: pattern text, dispatch package, declaration package and
/// `:sym<...>` key, before staticness checks and parsing.
pub(super) type RawTokenCandidate = (String, Symbol, Symbol, Option<String>);

/// Cache slot: the `TOKEN_DEFS_GEN` the entry was built under + the raw candidates.
type CachedRawCandidates = (u64, std::sync::Arc<Vec<RawTokenCandidate>>);

/// Argument-less memo slot: the generation, the raw list the candidates were
/// parsed from (to recognize an unchanged list after a token change
/// elsewhere), and the candidates.
type CachedParsedCandidates = (
    u64,
    std::sync::Arc<Vec<RawTokenCandidate>>,
    std::sync::Arc<TokenCandidates>,
);

thread_local! {
    /// Memoized argument-less subrule resolution: (pkg, name) → candidates
    /// with their patterns already parsed. Rebuilding this on every
    /// `<subrule>` reference dominated grammar matching (the registry walk in
    /// `collect_token_patterns_for_scope` scans every `token_defs` key, plus a
    /// `parse_regex` cache probe per candidate — together ~18% of a
    /// JSON-grammar parse profile). Entries record the `TOKEN_DEFS_GEN` they
    /// were built under; a stale generation rebuilds (same invalidation
    /// discipline as `REGEX_PARSE_CACHE` and the charclass cache).
    /// Keyed by interned symbols rather than `(String, String)`: this map is
    /// probed once per `<subrule>` reference, and building an owned two-`String`
    /// key just to look it up cost two allocations per probe — visible in a
    /// YAML-parse profile ([#7576](https://github.com/tokuhirom/mutsu/issues/7576)).
    static PARSED_TOKEN_CANDIDATES: std::cell::RefCell<
        rustc_hash::FxHashMap<(Symbol, Symbol), CachedParsedCandidates>,
    > = std::cell::RefCell::new(rustc_hash::FxHashMap::default());

    /// Memoized WITH-ARGS subrule resolution: (pkg, name, rendered-args) →
    /// parsed candidates. A parameterized rule (`multi rule expr($p)` called
    /// as `<expr(3)>`) re-resolves (bind args, eval body, bake params) on
    /// EVERY match-position probe; nested
    /// precedence-climbing grammars (P47) re-enter that per position and per
    /// LR-seed iteration, which is exponential without memoization. Same
    /// `TOKEN_DEFS_GEN` invalidation as above.
    ///
    /// An entry is stored only when the resolution read nothing the key does
    /// not carry, which the resolution reports for itself — see
    /// [`super::regex_arg_purity`]. That replaced a syntactic predicate over
    /// the pattern text (`pattern_static_modulo_params`), which rejected every
    /// `$<capture>` form — most of a real grammar's parameterized rules — while
    /// trusting the body evaluation and the argument expressions, which can
    /// read anything.
    ///
    /// Keyed by (pkg, name) symbols, then the rendered arguments, so a lookup
    /// borrows its key instead of copying the package, the name and the
    /// rendering into a fresh tuple per probe (#12917).
    static PARSED_TOKEN_ARG_CANDIDATES: std::cell::RefCell<
        rustc_hash::FxHashMap<(Symbol, Symbol), rustc_hash::FxHashMap<String, CachedCandidates>>,
    > = std::cell::RefCell::new(rustc_hash::FxHashMap::default());

    /// Memoized RAW (pre-parse) subrule resolution: (pkg, name) → each
    /// candidate's pattern SOURCE TEXT plus dispatch package and `:sym<...>`
    /// key, before any candidate is checked for staticness or parsed (#8265).
    ///
    /// This is what actually dominates the cost `PARSED_TOKEN_CANDIDATES`
    /// exists to avoid: `resolve_token_patterns_static_in_pkg` walks the whole
    /// `token_defs` registry and re-derives every candidate's pattern text
    /// (`instantiate_token_pattern`'s `format!`/`String::clone` per
    /// `:sym<...>` substitution) from scratch on every call, regardless of
    /// whether any candidate turns out to be non-static -- profiled at ~70%+
    /// of a grammar-heavy parse for a proto with even ONE candidate that
    /// declined `PARSED_TOKEN_CANDIDATES`, which fell back to re-running this
    /// whole walk on every single reference.
    ///
    /// Caching the raw text here separately means a proto with a genuinely
    /// dynamic sibling now pays only the comparatively cheap (~8% profiled)
    /// per-call `parse_regex` cost for that one candidate, never the registry
    /// walk again. Same `TOKEN_DEFS_GEN` invalidation as `PARSED_TOKEN_CANDIDATES`.
    static RAW_TOKEN_CANDIDATES: std::cell::RefCell<
        rustc_hash::FxHashMap<(Symbol, Symbol), CachedRawCandidates>,
    > = std::cell::RefCell::new(rustc_hash::FxHashMap::default());
}

impl Interpreter {
    /// Resolve an argument-less subrule to parsed candidates, memoized per
    /// (pkg, name). Returns `None` only when some candidate's pattern fails
    /// to parse outright — callers fall back to the uncached per-call path,
    /// which skips just the failing candidate instead of the whole set.
    ///
    /// A non-static candidate (its parse depends on runtime variable
    /// interpolation) no longer declines the memo for its siblings (#8265):
    /// the raw candidate list — the expensive part, see
    /// [`RAW_TOKEN_CANDIDATES`] — is always cached, and only the fully-PARSED
    /// form is skipped from the persistent cache when at least one candidate
    /// is non-static, so that one candidate's stale-value risk cannot reach
    /// its statically-cacheable siblings. It is still re-parsed on every call
    /// (correctly, since its parse depends on the current runtime value), but
    /// that per-call cost is now the cheap step (`parse_regex`, ~8% profiled),
    /// not the registry walk this function used to redo for the whole proto.
    ///
    /// `name_sym` is `name` interned. Callers that already hold it (every
    /// `<subrule>` reference does — the memoized [`NamedRegexLookupSpec`]
    /// carries it) pass it in rather than re-interning: this function is
    /// probed once per subrule reference at every position, and interning is a
    /// thread-local hash-map probe of the string, not a free operation
    /// ([#7576](https://github.com/tokuhirom/mutsu/issues/7576)).
    pub(super) fn resolve_parsed_token_candidates_in_pkg(
        &mut self,
        name: &str,
        name_sym: Symbol,
        pkg: Symbol,
    ) -> Option<std::sync::Arc<TokenCandidates>> {
        // `lookup`, not `intern` -- see `baked_param_name_sym` (#7766).
        debug_assert_eq!(Symbol::lookup(name), Some(name_sym));
        self.resolve_parsed_token_candidates_keyed(name, name_sym, false, pkg)
    }

    /// [`Self::resolve_parsed_token_candidates_in_pkg`] for a written
    /// `<subrule>` call: a dotted `<.name>` resolves without the body-lexical
    /// rules, under its own memo key (see [`crate::runtime::regex::regex_token_resolve::spec_resolution_key`]).
    pub(super) fn resolve_parsed_spec_candidates_in_pkg(
        &mut self,
        spec: &NamedRegexLookupSpec,
        pkg: Symbol,
    ) -> Option<std::sync::Arc<TokenCandidates>> {
        let (key, hide) = spec_resolution_key(spec);
        self.resolve_parsed_token_candidates_keyed(&spec.lookup_name, key, hide, pkg)
    }


    fn resolve_parsed_token_candidates_keyed(
        &mut self,
        name: &str,
        name_sym: Symbol,
        hide_lexicals: bool,
        pkg: Symbol,
    ) -> Option<std::sync::Arc<TokenCandidates>> {
        let tok_gen =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        let cache_key = (pkg, name_sym);
        let previous = PARSED_TOKEN_CANDIDATES.with(|c| c.borrow().get(&cache_key).cloned());
        if let Some((cached_gen, _, hit)) = &previous
            && *cached_gen == tok_gen
        {
            return Some(std::sync::Arc::clone(hit));
        }
        let (raw, dispatch_failed) = {
            let _hidden = crate::runtime::lexical_tokens::hide_lexical_tokens(hide_lexicals);
            self.resolve_raw_token_candidates_in_pkg(name, pkg, cache_key, tok_gen)
        };
        // A token change elsewhere made the entry stale. When the same
        // definitions are found again and every candidate's parse would
        // answer its recorded questions the same way (ADR-17640's plan
        // inputs), the old candidates are still right, and keeping the same
        // list keeps what was built from it (its proto NFA, #22704).
        if let Some((_, old_raw, old)) = previous
            && !dispatch_failed
            && *old_raw == *raw
            && self.parsed_candidates_still_hold(&old)
        {
            PARSED_TOKEN_CANDIDATES.with(|c| {
                c.borrow_mut()
                    .insert(cache_key, (tok_gen, raw, std::sync::Arc::clone(&old)));
            });
            return Some(old);
        }
        let mut parsed_list = Vec::with_capacity(raw.len());
        let mut all_static = !dispatch_failed;
        for (sub_pat, sub_pkg, owner_pkg, sym_key) in raw.iter() {
            if !crate::runtime::regex_parse::regex_pattern_is_static(sub_pat) {
                all_static = false;
            }
            let parsed = self.parse_candidate_in_pkg(sub_pat, *sub_pkg, *owner_pkg)?;
            parsed_list.push((parsed, *sub_pkg, *owner_pkg, sym_key.clone()));
        }
        let arc = std::sync::Arc::new(if dispatch_failed {
            TokenCandidates::with_failed_dispatch(parsed_list)
        } else if all_static {
            TokenCandidates::with_raw(parsed_list, std::sync::Arc::clone(&raw))
        } else {
            TokenCandidates::new(parsed_list)
        });
        if all_static {
            PARSED_TOKEN_CANDIDATES.with(|c| {
                c.borrow_mut()
                    .insert(cache_key, (tok_gen, raw, std::sync::Arc::clone(&arc)));
            });
        }
        Some(arc)
    }

    /// Would parsing each of `candidates` again, in its own package, give the
    /// same tree? Yes when every parse recorded its questions and each gets
    /// the same answer now (`PlanInputs::still_holds`).
    // Cost: O(c * q), c = candidates, q = questions each parse asked.
    fn parsed_candidates_still_hold(&mut self, candidates: &TokenCandidates) -> bool {
        let saved_pkg = self.current_package_sym();
        let mut holds = true;
        for (pattern, sub_pkg, _, _) in candidates.iter() {
            let Some(inputs) = pattern.derived.plan_inputs.get() else {
                holds = false;
                break;
            };
            if inputs.uncacheable {
                holds = false;
                break;
            }
            self.set_current_package_shared_sym(*sub_pkg);
            let still = crate::regex_syntax::parse::regex_parser::RegexParser::new(Some(&*self))
                .plan_inputs_still_hold(inputs);
            if !still {
                holds = false;
                break;
            }
        }
        if self.current_package_sym() != saved_pkg {
            self.set_current_package_shared_sym(saved_pkg);
        }
        holds
    }

    /// The raw (pre-parse) candidate list behind
    /// [`Self::resolve_parsed_token_candidates_in_pkg`], memoized in
    /// [`RAW_TOKEN_CANDIDATES`] independently of whether any candidate is
    /// static — see that cache's doc comment for why this split is the fix.
    ///
    /// The flag is `true` when the call is a protoless multi call whose
    /// dispatch died. The list is then every candidate (an analysis reading it
    /// stays sound), and neither it nor the candidates built from it may be
    /// memoized: the call that runs raises the error, again each time.
    fn resolve_raw_token_candidates_in_pkg(
        &mut self,
        name: &str,
        pkg: Symbol,
        cache_key: (Symbol, Symbol),
        tok_gen: u64,
    ) -> (std::sync::Arc<Vec<RawTokenCandidate>>, bool) {
        if let Some(hit) = RAW_TOKEN_CANDIDATES.with(|c| {
            c.borrow()
                .get(&cache_key)
                .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                .map(|(_, v)| std::sync::Arc::clone(v))
        }) {
            crate::vm::vm_stats::record_regex_raw_token_candidates(true);
            return (hit, false);
        }
        crate::vm::vm_stats::record_regex_raw_token_candidates(false);
        let list = self.resolve_token_patterns_static_in_pkg(name, pkg);
        let (list, failed) = match self.narrow_protoless_static(name, pkg, &list) {
            Ok(narrowed) => (narrowed.unwrap_or(list), false),
            Err(_) => (list, true),
        };
        let raw = std::sync::Arc::new(list);
        if !failed {
            RAW_TOKEN_CANDIDATES.with(|c| {
                c.borrow_mut()
                    .insert(cache_key, (tok_gen, std::sync::Arc::clone(&raw)));
            });
        }
        (raw, failed)
    }

    /// Parse a candidate's pattern in its OWN package so nested unqualified
    /// token references (notably char-class `<+name>` items) resolve against
    /// the grammar that defines them, not the outer caller's package. The
    /// variables it interpolates are those of `owner_pkg`, the package its code
    /// runs in (`rule_code_package`).
    pub(crate) fn parse_candidate_in_pkg(
        &mut self,
        sub_pat: &str,
        sub_pkg: Symbol,
        owner_pkg: Symbol,
    ) -> Option<std::sync::Arc<RegexPattern>> {
        let saved_pkg = self.current_package_sym();
        let switch_pkg = saved_pkg != sub_pkg;
        if switch_pkg {
            self.set_current_package_shared_sym(sub_pkg);
        }
        // A token/rule body may reference a `my` variable declared in its own
        // grammar body (`grammar G { my @opts = ...; token t:sym<x> { ...
        // @opts ... } }`). Such a body-level `my` is unbound from `self.env`
        // once the body finishes (its authoritative copy lives only in
        // `package_lexicals` — see the class-body-my-lexical-scope fix), and
        // method dispatch re-injects it fresh on every call
        // (`inject_class_body_statics`). A non-static pattern (one containing
        // a `@`/`$`/`%` interpolation) is re-parsed on every match attempt via
        // this function, so without the same re-injection here, `@opts`
        // silently resolves to Nil during interpolation and the array
        // vanishes from the compiled pattern instead of becoming its declared
        // alternation.
        // The parameters the call bound (declared in the text,
        // `mark_rule_params`) are nearer than those.
        let params: Vec<(Symbol, Option<Value>)> =
            super::regex_rule_params::split_rule_params(sub_pat)
                .into_iter()
                .flat_map(|(names, _)| names)
                .map(Symbol::intern)
                .map(|name| (name, self.env.get_sym(name).cloned()))
                .collect();
        // They are bound for the parse alone: the env is that of the code
        // that started the match, which may have a variable of the name.
        let mut shadowed: Vec<(Symbol, Option<Value>)> = Vec::new();
        // A rule written in another package's body does not see them.
        if owner_pkg == sub_pkg {
            self.inject_class_body_statics_saving(sub_pkg.as_str(), &mut shadowed);
        }
        self.restore_class_body_statics(params.into_iter());
        let parsed =
            self.with_declaring_body_statics(owner_pkg, |this| {
                // By name too, the variables of a role's rule are the role's.
                let _scope = this
                    .is_composition_scope(owner_pkg)
                    .then(|| this.enter_package_guarded_sym(owner_pkg));
                this.parse_regex_for_match(sub_pat)
            });
        self.restore_class_body_statics(shadowed.into_iter());
        if let Some(parsed) = &parsed
            && crate::runtime::regex_parser::RegexParser::is_ratcheted(sub_pat)
        {
            parsed
                .derived
                .declared_ratchet
                .store(true, std::sync::atomic::Ordering::Relaxed);
        }
        if switch_pkg {
            self.set_current_package_shared_sym(saved_pkg);
        }
        parsed
    }


    /// Parsed candidates for a subrule reference: memoized fast path for the
    /// argument-less case, per-call resolution + parse otherwise (candidates
    /// whose pattern fails to parse are skipped, as before). The second value
    /// reports whether the RAW resolution found nothing — that (not an empty
    /// parsed list) drives the method-subrule fallback.
    pub(super) fn parsed_subrule_candidates(
        &mut self,
        spec: &NamedRegexLookupSpec,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> (std::sync::Arc<TokenCandidates>, bool) {
        if let Some(own) = self.literal_qualified_spec(spec, pkg) {
            return self.parsed_registry_subrule_candidates(&own, pkg, arg_values);
        }
        let (candidates, raw_empty) = self.parsed_registry_subrule_candidates(spec, pkg, arg_values);
        // No rule of the name: a `my regex` of the executing method's class
        // body is the lexical `<name>` calls (#21432).
        if raw_empty
            && let Some(amp) = self.frame_lexical_spec(spec)
        {
            if !amp.token_lookup {
                return self.parsed_registry_subrule_candidates(&amp, pkg, arg_values);
            }
            if let Some(hit) = self.lexical_regex_subrule_candidates(&amp, pkg, arg_values) {
                return (hit, false);
            }
        }
        (candidates, raw_empty)
    }

    /// [`Self::parsed_subrule_candidates`] without the executing method's
    /// lexical rules.
    fn parsed_registry_subrule_candidates(
        &mut self,
        spec: &NamedRegexLookupSpec,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> (std::sync::Arc<TokenCandidates>, bool) {
        // `<&$re('a')>` / `<&re: 'a'>` may name a *lexical* holding a Regex
        // value rather than a registry rule. That resolution reads the
        // caller's scope, so it runs ahead of — and never enters — the memos
        // below, which are keyed by name alone.
        if crate::runtime::regex::regex_lexical_ref::may_name_lexical_regex(spec)
            && let Some(hit) = self.lexical_regex_subrule_candidates(spec, pkg, arg_values)
        {
            return (hit, false);
        }
        let (memo_sym, _) = spec_resolution_key(spec);
        if arg_values.is_empty()
            && !self.argless_call_needs_binding(&spec.lookup_name, pkg)
            && let Some(hit) = self.resolve_parsed_spec_candidates_in_pkg(spec, pkg)
        {
            let raw_empty = hit.is_empty();
            return (hit, raw_empty);
        }
        // With-args memoization (see PARSED_TOKEN_ARG_CANDIDATES).
        let args_fp = if arg_values.is_empty() {
            None
        } else {
            let mut fp = String::with_capacity(8 * arg_values.len());
            for v in arg_values {
                fp.push('\u{0}');
                // Whether the value takes the runtime-parameter path
                // (`regex_rule_params`): a value that does not can render
                // like one that does (`(1,)` and `1`).
                fp.push(if super::regex_rule_params::arg_binds_by_identity(v) {
                    'i'
                } else {
                    'b'
                });
                push_named_regex_arg_value(&mut fp, v);
            }
            Some(fp)
        };
        let tok_gen =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        if let Some(fp) = &args_fp
            && let Some(hit) = PARSED_TOKEN_ARG_CANDIDATES.with(|c| {
                c.borrow()
                    .get(&(pkg, memo_sym))
                    .and_then(|by_args| by_args.get(fp.as_str()))
                    .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                    .map(|(_, v)| std::sync::Arc::clone(v))
            })
        {
            let raw_empty = hit.is_empty();
            return (hit, raw_empty);
        }
        // Resolve with the purity flag cleared, so it reports only THIS
        // resolution's reads; `with_memo_window` ORs it back into the enclosing
        // one on the way out. Everything the entry would have to be a function
        // of — the rule bodies, the argument expressions, the parameter
        // binding, and the parse of each resolved candidate — runs inside.
        let ((raw_empty, arc), consulted_ambient) =
            super::regex_arg_purity::with_memo_window(|| {
                let raw = self.resolve_named_regex_candidates_in_pkg(spec, pkg, arg_values);
                let raw_empty = raw.is_empty();
                let mut parsed_list = Vec::with_capacity(raw.len());
                for (sub_pat, sub_pkg, owner_pkg, sym_key) in raw {
                    if let Some(parsed) = self.parse_candidate_in_pkg(&sub_pat, sub_pkg, owner_pkg) {
                        parsed_list.push((parsed, sub_pkg, owner_pkg, sym_key));
                    }
                }
                (
                    raw_empty,
                    std::sync::Arc::new(TokenCandidates::new(parsed_list)),
                )
            });
        if let Some(fp) = args_fp
            && !consulted_ambient
        {
            PARSED_TOKEN_ARG_CANDIDATES.with(|c| {
                let mut cache = c.borrow_mut();
                // The key carries the RENDERED arguments, which are runtime
                // data: a grammar parameterized on the text it is parsing
                // (`<block($indent)>` over a deep document) mints a fresh key
                // per distinct value. Bound it the way
                // `REGEX_SUBPATTERN_PARSE_CACHE` is bounded, for the same
                // reason and at the same cost — dropping the memo buys back
                // re-resolutions and nothing else.
                let by_args = cache.entry((pkg, memo_sym)).or_default();
                if by_args.len() >= crate::runtime::regex_parse::SUBPATTERN_PARSE_CACHE_MAX {
                    by_args.clear();
                }
                by_args.insert(fp, (tok_gen, std::sync::Arc::clone(&arc)));
            });
        }
        (arc, raw_empty)
    }

    pub(crate) fn resolve_token_defs_in_pkg(
        &self,
        name: &str,
        pkg: Symbol,
    ) -> Vec<Arc<FunctionDef>> {
        let name_sym = Symbol::intern(name);
        if crate::qualified::is_qualified(name_sym) {
            // A qualified subrule (`<Schema::Core::element>`) is written relative
            // to the package it appears in, so `Schema::Core` inside `module
            // YAMLish` means `YAMLish::Schema::Core`. Try the name as written
            // first, then under each enclosing package.
            let mut out = self.collect_qualified_token_defs(name_sym);
            for scope in self.qualified_name_scopes(pkg) {
                if !out.is_empty() {
                    break;
                }
                out =
                    self.collect_qualified_token_defs(crate::qualified::qualified(scope, name_sym));
            }
            return out;
        }
        let mut out = self.types.resolve_unqualified_token_defs_in_pkg(name, pkg);
        if crate::runtime::lexical_tokens::lexical_tokens_hidden() {
            out.retain(|def| self.types.is_rule_owner(def.package));
        }
        out
    }

    /// The `<Pkg::rule>` half of [`Self::resolve_token_defs_in_pkg`]: every
    /// candidate registered under this exact qualified name, including the proto
    /// variants and the ones the qualifier's ancestors contribute.
    pub(super) fn collect_qualified_token_defs(&self, name_sym: Symbol) -> Vec<Arc<FunctionDef>> {
        let name_sym = self.qualified_token_identity(name_sym);
        let name = name_sym.as_str();
        let mut out = Vec::new();
        if let Some(defs) = self.types.routines().token_defs.get(&name_sym) {
            out.extend(defs.clone());
        }
        for &key in self.types.proto_variant_keys_sorted(name).iter() {
            if let Some(defs) = self.types.routines().token_defs.get(&key) {
                out.extend(defs.clone());
            }
        }
        // Walk the MRO for qualified names, merging proto candidates from
        // every ancestor (dedup by candidate identity, derived-first).
        if let Some((qual_pkg, token_name)) = crate::qualified::split_qualified(name_sym) {
            let (qual_pkg, token_name) = (qual_pkg.as_str(), token_name.as_str());
            let mut seen: std::collections::HashSet<String> = out
                .iter()
                .map(|d| crate::runtime::resolution::token_def_identity(d.name.as_str(), token_name))
                .collect();
            let mro = self.types.rule_scopes(qual_pkg, Symbol::intern(token_name));
            for ancestor in &mro {
                if ancestor == qual_pkg {
                    continue;
                }
                self.types.collect_token_defs_for_scope_dedup(ancestor, token_name, &mut out, &mut seen);
            }
            self.types.settle_rule_defs(&mro, token_name, &mut out);
        }
        out
    }


    pub(super) fn resolve_token_patterns_with_args_in_pkg(
        &mut self,
        name: &str,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> Vec<(String, Symbol, Symbol, Option<String>)> {
        let mut out = Vec::new();
        // The same test the call's window applies before binding them
        // (`install_runtime_rule_params`).
        let runtime_params = self.runtime_rule_params(name, pkg).filter(|names| {
            names.len() == arg_values.len()
                && arg_values
                    .iter()
                    .all(super::regex_rule_params::arg_binds_by_identity)
        });
        let defs = self.resolve_token_defs_in_pkg(name, pkg);
        // Several candidates and no proto: the call is an ordinary multi
        // dispatch, so ONE candidate runs (or the call dies as ambiguous).
        let defs = match self.dispatch_protoless_multi(name, pkg, &defs, arg_values) {
            MultiVerdict::Winner(winner) => vec![winner],
            MultiVerdict::Failed(err) => {
                super::regex_arg_purity::note_opaque_read();
                super::super::regex_parse::PENDING_REGEX_ERROR.with(|slot| {
                    *slot.borrow_mut() = Some(err);
                });
                return out;
            }
            MultiVerdict::NotApplicable => defs,
        };
        // Rakudo multi semantics: a candidate whose literal parameter values
        // exactly match the arguments is narrower than a generic (`$p`)
        // candidate and wins the dispatch outright — `<expr(0)>` must pick
        // `multi rule expr(0)` alone, not also try `expr($p)` (whose body may
        // recurse with no base case, 99problems-41-to-50.t P47).
        let literal_matches: Vec<_> = defs
            .iter()
            .filter(|def| {
                let positional: Vec<_> = def
                    .param_defs
                    .iter()
                    .filter(|pd| !pd.named && !super::regex_rule_nameds::is_slurpy_hash(pd))
                    .collect();
                positional.len() == arg_values.len()
                    && !positional.is_empty()
                    && positional
                        .iter()
                        .zip(arg_values)
                        .all(|(pd, arg)| pd.literal_value.as_ref().is_some_and(|lit| arg == lit))
            })
            .cloned()
            .collect();
        let defs = if literal_matches.is_empty() {
            // No exact literal candidate: drop candidates whose literal params
            // MISMATCH the args (`<expr(1)>` must not run `multi rule expr(0)`
            // — bind_function_args_values does not enforce literal values).
            defs.into_iter()
                .filter(|def| {
                    def.param_defs
                        .iter()
                        .filter(|pd| !pd.named)
                        .zip(arg_values)
                        .all(|(pd, arg)| {
                            pd.literal_value.as_ref().is_none_or(|lit| arg == lit)
                        })
                })
                .collect()
        } else {
            literal_matches
        };
        let mut first_binding_error = None;
        let mut bound_candidate = false;
        for def in defs {
            let params: Vec<String> = def
                .param_defs
                .iter()
                .map(|pd| pd.name.clone())
                .chain(def.params.iter().cloned())
                .collect();
            let (resolved, _) = super::regex_arg_purity::with_resolution(params, || {
                // Binding evaluates a parameter default or a `where` clause in
                // the isolated env — arbitrary expressions over the caller's
                // lexical scope, which the memo key does not carry.
                if def
                    .param_defs
                    .iter()
                    .any(|pd| pd.default.is_some() || pd.where_constraint.is_some())
                {
                    super::regex_arg_purity::note_opaque_read();
                }
                // Likewise the body: a constant one (the usual `token
                // t($p) { … }`, whose body is the regex literal itself)
                // evaluates to itself, anything else runs code.
                if !body_is_constant(&def.body) {
                    super::regex_arg_purity::note_opaque_read();
                }
                self.resolve_one_token_pattern_with_args(&def, arg_values, runtime_params.as_deref())
            });
            match resolved {
                Ok(mut candidates) => {
                    bound_candidate = true;
                    // An inherited rule dispatches its own subrules virtually
                    // through the receiver grammar, exactly as the argument-less
                    // path does (`resolve_unqualified_token_patterns_in_pkg`):
                    // under `grammar Top is A is B`, a rule of `A` calling a
                    // rule only `B` declares must find it.
                    for entry in candidates.iter_mut() {
                        if entry.1 != pkg
                            && self
                                .types.mro_readonly(pkg.as_str())
                                .iter()
                                .any(|scope| scope.as_str() == entry.1.as_str())
                        {
                            entry.1 = pkg;
                        }
                    }
                    out.extend(candidates);
                }
                Err(err) => {
                    if first_binding_error.is_none() {
                        first_binding_error = Some(err);
                    }
                }
            }
        }
        if !bound_candidate && let Some(err) = first_binding_error {
            // An empty candidate list alone means "no match" to the regex
            // engine. Preserve a binding error for the match entry point, and
            // do not memoize this error as an ordinary empty candidate list.
            super::regex_arg_purity::note_opaque_read();
            super::super::regex_parse::PENDING_REGEX_ERROR.with(|slot| {
                *slot.borrow_mut() = Some(err);
            });
        }
        out
    }


    /// One candidate of [`Self::resolve_token_patterns_with_args_in_pkg`]: bind
    /// the arguments over an isolated copy of the env
    /// ([`Self::run_regex_sub_eval`]) in the token's package, evaluate the body,
    /// and render the resulting pattern.
    ///
    /// With `runtime_params` (the rule's parameters are bound per call, see
    /// `regex_rule_params`), the binding only validates the arguments, and the
    /// pattern is the body unchanged behind its parameter declaration block:
    /// the same text for every argument list.
    fn resolve_one_token_pattern_with_args(
        &mut self,
        def: &Arc<FunctionDef>,
        arg_values: &[Value],
        runtime_params: Option<&[String]>,
    ) -> Result<Vec<RawTokenCandidate>, RuntimeError> {
        let env = self.env.clone();
        // The defaults and constraints of a role's rule mean what is around the
        // role.
        let package = self.types.rule_code_package(def);
        self.run_regex_sub_eval(env, Some(package), |interp| {
            let mut out = Vec::new();
            if def.composed_role.is_some() {
                interp.bind_token_def_capture(def);
            }
            let accepted = super::regex_rule_nameds::accepted_args(&def.param_defs, arg_values);
            interp.refuse_extra_rule_positionals(def, &accepted)?;
            interp.bind_function_args_values(&def.param_defs, &def.params, &accepted)?;
            let invocation_id = interp.async_state.take_invocation_id();
            let frame = super::super::RoutineFrame {
                package: def.package,
                lexical_package: None,
                name: def.name,
                line: None,
                file: None,
                is_method: false,
                is_submethod: false,
                is_block: false,
                is_inlined_block: false,
                is_hidden_from_backtrace: false,
                def_file: None,
                invocation_id,
                callable_id: 0,
                outer_id: 0,
                code: 0,
                fixtures: 0,
                unit_scoped: false,
                fixtures_floor: 0,
                value_only_result: false,
                display: Default::default(),
            };
            interp.record_profile_routine_frame(&frame);
            interp.routine_stack.push(frame);
            let result = interp.eval_decl_body_value(def);
            interp.routine_stack.pop();
            let value = match result {
                Ok(v) => Some(v),
                Err(e) if e.return_value.is_some() => e.return_value,
                Err(_) => None,
            };
            if let Some(value) = value {
                let pattern = match value.view() {
                    ValueView::Regex(pat) => pat.to_string(),
                    ValueView::Str(s) => s.to_string(),
                    ValueView::Nil => String::new(),
                    _ => value.to_string_value(),
                };
                if let Some(names) = runtime_params {
                    let sym_val = crate::regex_sym::extract_sym_adverb(def.name.as_str());
                    out.push((
                        super::regex_rule_params::mark_rule_params(names, &pattern),
                        def.package,
                        interp.types.rule_code_package(def),
                        sym_val,
                    ));
                    return Ok(out);
                }
                // Bake the bound parameter values into any `{ ... }` code
                // blocks of the pattern. This is needed because regex code
                // blocks execute in the outer interpreter env (which does
                // not contain the subrule's bound params).
                let param_names: Vec<String> = def
                    .param_defs
                    .iter()
                    // A slurpy `*@x` is baked too: its bound array is read as
                    // `@x` (`param_read_at`, #18670). A slurpy hash is in the
                    // call's window (`slurpy_hash_binding`).
                    // A sigilless one is a term of the call's window
                    // (`sigilless_param_bindings`).
                    .filter(|pd| {
                        !pd.name.is_empty() && !pd.sigilless && !super::regex_rule_nameds::is_slurpy_hash(pd)
                    })
                    .map(|pd| {
                        pd.name
                            .trim_start_matches([':', '@', '%', '&', '!', '.', '*'])
                            .to_string()
                    })
                    .collect();
                let thunks: Vec<_> =
                    super::regex_qq_token_scope::body_qq_thunks(&def.body).collect();
                let pattern = interp.splice_param_qq_results(pattern, &thunks, &param_names);
                let pattern =
                    interp.bake_bound_params_into_regex_code_blocks(&pattern, &param_names);
                let pattern = interp.interpolate_bound_regex_scalars(&pattern);
                let instantiated = interp.bake_bound_params_into_regex_arguments(&pattern, &param_names);
                let sym_val = crate::regex_sym::extract_sym_adverb(def.name.as_str());
                let code_package = interp.types.rule_code_package(def);
                out.push((instantiated, def.package, code_package, sym_val));
            }
            Ok(out)
        })
    }

    pub(super) fn resolve_named_regex_candidates_in_pkg(
        &mut self,
        spec: &NamedRegexLookupSpec,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> Vec<(String, Symbol, Symbol, Option<String>)> {
        if let Some(own) = self.literal_qualified_spec(spec, pkg) {
            return self.resolve_registry_regex_candidates_in_pkg(&own, pkg, arg_values);
        }
        let out = self.resolve_registry_regex_candidates_in_pkg(spec, pkg, arg_values);
        // No rule of the name: a `my regex` of the executing method's class
        // body is the lexical `<name>` calls (#21432).
        if out.is_empty()
            && let Some(amp) = self.frame_lexical_spec(spec)
        {
            if !amp.token_lookup {
                return self.resolve_registry_regex_candidates_in_pkg(&amp, pkg, arg_values);
            }
            if let Some(value) = self.frame_lexical_regex(&amp.lookup_name[1..])
                && let Some(pattern) = self.instantiate_regex_value_with_args(&value, arg_values)
            {
                return vec![(pattern, pkg, pkg, None)];
            }
        }
        out
    }

    /// [`Self::resolve_named_regex_candidates_in_pkg`] without the executing
    /// method's lexical rules.
    fn resolve_registry_regex_candidates_in_pkg(
        &mut self,
        spec: &NamedRegexLookupSpec,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> Vec<(String, Symbol, Symbol, Option<String>)> {
        let _hidden =
            crate::runtime::lexical_tokens::hide_lexical_tokens(spec_resolution_key(spec).1);
        if arg_values.is_empty() && !self.argless_call_needs_binding(&spec.lookup_name, pkg) {
            let list = self.resolve_token_patterns_static_in_pkg(&spec.lookup_name, pkg);
            match self.narrow_protoless_static(&spec.lookup_name, pkg, &list) {
                Ok(narrowed) => narrowed.unwrap_or(list),
                Err(err) => {
                    super::super::regex_parse::PENDING_REGEX_ERROR.with(|slot| {
                        *slot.borrow_mut() = Some(err);
                    });
                    Vec::new()
                }
            }
        } else {
            self.resolve_token_patterns_with_args_in_pkg(&spec.lookup_name, pkg, arg_values)
        }
    }

    /// Whether an argument-less `<name>` still has a defaulted parameter to
    /// bind (see [`super::regex_dynparams::token_defs_need_binding`]).
    // Cost: O(1) when no rule declares a defaulted parameter; otherwise
    // O(s * m + c * p), s = enclosing scopes, m = MRO length, c = candidates,
    // p = parameters per candidate.
    fn argless_call_needs_binding(&self, name: &str, pkg: Symbol) -> bool {
        super::regex_dynparams::ANY_DEFAULTED_TOKEN_PARAM.load(std::sync::atomic::Ordering::Relaxed)
            && super::regex_dynparams::token_defs_need_binding(
                &self.resolve_token_defs_in_pkg(name, pkg),
            )
    }


}

/// The memo key a spec's candidates are cached under, and whether its
/// resolution hides the body-lexical rules. A dotted `<.name>` is a method
/// call in rakudo and never reaches a `my token name` (#22244), so once a
/// lexical rule exists it resolves apart from `<name>`, keyed by its
/// silent marker (a spelling no rule name produces).
// Cost: one relaxed load.
pub(super) fn spec_resolution_key(spec: &NamedRegexLookupSpec) -> (Symbol, bool) {
    if spec.is_method_call() && crate::runtime::lexical_tokens::lexical_tokens_exist() {
        (spec.silent_marker_sym, true)
    } else {
        (spec.lookup_sym, false)
    }
}

/// Is `name` in `pkg` resolved by the argument-less memo
/// ([`PARSED_TOKEN_CANDIDATES`]) under the current token generation? Only a
/// fully static rule is, so a caller may keep a verdict derived from the
/// candidates exactly when this holds.
// Cost: O(1) expected (one hash probe).
pub(super) fn parsed_candidates_are_memoized(name_sym: Symbol, pkg: Symbol) -> bool {
    let tok_gen =
        crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
    PARSED_TOKEN_CANDIDATES.with(|c| {
        c.borrow()
            .get(&(pkg, name_sym))
            .is_some_and(|(cached_gen, _, _)| *cached_gen == tok_gen)
    })
}

/// True when `body` evaluates to a constant — every statement is a line
/// marker or a literal, so running it reads nothing. `Expr::Literal` is
/// exactly what the compiler turns into a `LoadConst`.
fn body_is_constant(body: &[crate::ast::Stmt]) -> bool {
    body.iter().all(|stmt| {
        matches!(
            stmt,
            crate::ast::Stmt::SetLine(..)
                | crate::ast::Stmt::Expr(crate::ast::Expr::Literal(_) | crate::ast::Expr::Host(_))
        )
    })
}

/// [`format_named_regex_arg_value`] appended to `out`, without the
/// intermediate `String` for the common integer argument
/// (`<block-node($indent)>`).
// Cost: O(r), r = the rendering's length.
fn push_named_regex_arg_value(out: &mut String, value: &Value) {
    use std::fmt::Write;
    match value.view() {
        ValueView::Int(i) => {
            let _ = write!(out, "{i}");
        }
        _ => out.push_str(&format_named_regex_arg_value(value)),
    }
}

pub(super) fn format_named_regex_arg_value(value: &Value) -> String {
    match value.view() {
        // Rendered back into the pattern text as `<rule("…")>` and
        // re-parsed, so every interpolation trigger has to be escaped —
        // not just the backslash and the closing quote.
        ValueView::Str(s) => {
            format!("\"{}\"", crate::runtime::regex::regex_interpolate::escape_for_double_quoted(&s))
        }
        ValueView::Bool(true) => "True".to_string(),
        ValueView::Bool(false) => "False".to_string(),
        ValueView::Nil => "Nil".to_string(),
        _ => value.to_string_value(),
    }
}

impl crate::runtime::type_state::TypeState {
    /// The first scope of `class`'s MRO behind its method `name` that declares
    /// a rule of that name: what the method overrides. `method_owner` is where
    /// the method is declared, when known.
    // Cost: O(1) in a program without rules; else O(d), d = MRO depth.
    pub(crate) fn rule_behind_method(
        &self,
        class: Symbol,
        name: Symbol,
        method_owner: Option<Symbol>,
    ) -> Option<Symbol> {
        if self.routines().token_defs.is_empty() {
            return None;
        }
        let mro: Vec<Symbol> = self
            .mro_readonly(class.as_str())
            .iter()
            .map(|scope| Symbol::intern(scope))
            .collect();
        let at = mro.iter().position(|&scope| match method_owner {
            Some(owner) => scope == owner,
            None => self.scope_has_public_method(scope, name, scope != class),
        })?;
        mro[at + 1..].iter().copied().find(|&scope| self.scope_has_rule(scope, name))
    }

    /// Whether the grammar or role `scope` itself declares a rule `name`, a
    /// proto's candidates included.
    // Cost: O(1) expected, plus the proto candidates' memoized listing.
    pub(crate) fn scope_has_rule(&self, scope: Symbol, name: Symbol) -> bool {
        let key = crate::qualified::qualified(scope, name);
        self.routines().token_defs.contains_key(&key)
            || !self.proto_variant_keys_sorted(key.as_str()).is_empty()
    }

    /// Whether the class or role `scope` itself declares a public method
    /// `name`. A `token` is not one, nor is a stub: an inherited rule
    /// satisfies what a role requires. For the grammar being matched itself
    /// `is_ancestor` is false; a submethod of any other scope is not inherited.
    // Cost: O(c), c = the scope's candidates of the name.
    pub(crate) fn scope_has_public_method(&self, scope: Symbol, name: Symbol, is_ancestor: bool) -> bool {
        self.registry().has_implemented_public_method(scope, name, is_ancestor)
    }

    /// The scopes of `class`'s MRO whose rules `name` a call sees: a method of
    /// that name overrides the rules of the scopes behind it (#25591).
    // Cost: O(s * c), s = the MRO's length, c = the candidates per scope.
    pub(crate) fn rule_scopes(&self, class: &str, name: Symbol) -> Vec<String> {
        let mut scopes = self.mro_readonly(class);
        let method_at = scopes.iter().position(|scope| {
            let is_ancestor = scope != class;
            let scope = Symbol::intern(scope);
            self.scope_has_public_method(scope, name, is_ancestor) && !self.scope_has_rule(scope, name)
        });
        if let Some(at) = method_at {
            scopes.truncate(at + 1);
        }
        scopes
    }

    fn resolve_unqualified_token_defs_in_pkg(
        &self,
        name: &str,
        pkg: Symbol,
    ) -> Vec<Arc<FunctionDef>> {
        let mut out = Vec::new();
        if !pkg.is_empty() {
            // Walk the MRO of pkg, merging proto candidates from every class:
            // a derived grammar adding `rule statement:sym<repeat>` keeps the
            // base grammar's candidates (advent2009-day24).
            // A scope's body-lexical rule (`my token name`) comes before its
            // own rules of that name (`crate::runtime::lexical_tokens`).
            let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();
            // Only the package's own lexical is in scope here; see
            // `resolve_unqualified_token_patterns_in_pkg`.
            let mro = self.rule_scopes(pkg.as_str(), Symbol::intern(name));
            for scope in &mro {
                if scope.as_str() == pkg.as_str()
                    && crate::runtime::lexical_tokens::lexical_is_packages_own(scope, name)
                {
                    self.collect_lexical_token_defs(scope, name, &mut out, &mut seen);
                }
                self.collect_token_defs_for_scope_dedup(scope, name, &mut out, &mut seen);
            }
            self.settle_rule_defs(&mro, name, &mut out);
            if !out.is_empty() {
                return out;
            }
            let lexical_ancestors = if crate::runtime::lexical_tokens::lexical_tokens_exist() {
                self.mro_readonly(pkg.as_str())
            } else {
                Vec::new()
            };
            for scope in lexical_ancestors.iter().skip(1) {
                self.collect_lexical_token_defs(scope, name, &mut out, &mut seen);
                if !out.is_empty() {
                    return out;
                }
            }
            // Namespace nesting is lexical visibility, but it is not
            // represented in a role/class MRO. A method in `X::RR` must be
            // able to resolve the `my regex nr` registered under `X`.
            for scope in crate::qualified::package_ancestors(pkg).skip(1) {
                self.collect_lexical_token_defs(scope.as_str(), name, &mut out, &mut seen);
                self.collect_token_defs_for_scope_dedup(scope.as_str(), name, &mut out, &mut seen);
                if !out.is_empty() {
                    return out;
                }
            }
        }
        self.collect_token_defs_for_scope("GLOBAL", name, &mut out);
        out
    }
}
