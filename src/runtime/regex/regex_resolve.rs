use crate::value::ExprConstantExt;
use super::super::*;
use super::regex_helpers::{NamedRegexLookupSpec, PENDING_REGEX_GOAL_FAILURE};
use crate::symbol::Symbol;
use crate::value::ValueView;
use crate::core_ext::RegexCapturesRegexBackrefScopeExt;

impl Interpreter {
    /// A qualified subrule names the grammar's public binding, while its
    /// token definitions belong to the grammar's logical type identity.
    // Cost: O(1) expected after the qualified name's first memoized split/build.
    pub(in crate::runtime) fn qualified_token_identity(&self, name: Symbol) -> Symbol {
        let Some((owner, member)) = crate::qualified::split_qualified(name) else {
            return name;
        };
        // A `my grammar G` has a declaration-specific storage identity such as
        // `G\0<id>`. Its public `G` binding lives in the lexical type namespace,
        // so resolve that binding before looking for a package name.
        if let Some(ValueView::Package(identity)) =
            self.lexical_type_binding_sym(owner).as_ref().map(Value::view)
        {
            return crate::qualified::qualified(identity, member);
        }
        if let Some(identity) = self.types.registry().compound_binding_identities.get(&owner) {
            return crate::qualified::qualified(*identity, member);
        }
        // A lexical type a package body's rule names (`<.In::t>` for the
        // body's `my grammar In`), tried under the declaring package (#21471).
        self.types.routines()
            .token_lexical_types
            .get(&owner)
            .map(|identity| crate::qualified::qualified(*identity, member))
            .unwrap_or(name)
    }

    pub(in crate::runtime) fn clear_pending_goal_failure() {
        PENDING_REGEX_GOAL_FAILURE.with(|slot| {
            *slot.borrow_mut() = None;
        });
    }

    pub(in crate::runtime) fn take_pending_goal_failure() -> Option<(String, usize)> {
        PENDING_REGEX_GOAL_FAILURE.with(|slot| slot.borrow_mut().take())
    }

    pub(super) fn record_goal_failure(goal: &str, pos: usize) {
        PENDING_REGEX_GOAL_FAILURE.with(|slot| {
            let mut slot = slot.borrow_mut();
            let replace = slot
                .as_ref()
                .map(|(_, best_pos)| pos >= *best_pos)
                .unwrap_or(true);
            if replace {
                *slot = Some((goal.to_string(), pos));
            }
        });
    }

    pub(super) fn regex_escape_literal(text: &str) -> String {
        let mut out = String::new();
        for ch in text.chars() {
            if ch.is_ascii_alphanumeric() || ch == '_' {
                out.push(ch);
            } else if ch.is_whitespace() {
                // `\ ` is the unspace form, not an escaped literal — see
                // `escape_regex_scalar_literal`.
                out.push_str(&format!("\\x[{:02X}]", ch as u32));
            } else {
                out.push('\\');
                out.push(ch);
            }
        }
        out
    }

    pub(in crate::runtime) fn extract_sym_adverb(name: &str) -> Option<String> {
        // Try «» delimiters first (handles values containing '>')
        let french_marker = ":sym\u{ab}";
        if let Some(start_idx) = name.find(french_marker) {
            let start = start_idx + french_marker.len();
            let rest = &name[start..];
            let end = rest.find('\u{bb}')?;
            return Some(rest[..end].to_string());
        }
        let marker = ":sym<";
        let start = name.find(marker)? + marker.len();
        let rest = &name[start..];
        let end = rest.find('>')?;
        Some(rest[..end].to_string())
    }

    /// Proto-candidate identity of a token key for dedup: the adverb value of
    /// both the `:sym<int>` form (via [`Self::extract_sym_adverb`]) and its
    /// `:<int>` / `:«int»` shorthand. The shorthand differs only in that it does
    /// NOT bind a `<sym>` literal (so `instantiate_token_pattern` — which stays
    /// on `extract_sym_adverb` — leaves the shorthand body untouched), but its
    /// candidates must still get a distinct identity or the dedup walk collapses
    /// `element:<int>` and `element:<word>` into one (YAMLish `Schema::JSON`).
    pub(in crate::runtime) fn extract_variant_ident(name: &str) -> Option<String> {
        if let Some(v) = Self::extract_sym_adverb(name) {
            return Some(v);
        }
        let french = ":\u{ab}";
        if let Some(i) = name.find(french) {
            let rest = &name[i + french.len()..];
            let end = rest.find('\u{bb}')?;
            return Some(rest[..end].to_string());
        }
        if let Some(i) = name.find(":<") {
            let rest = &name[i + 2..];
            let end = rest.find('>')?;
            return Some(rest[..end].to_string());
        }
        // Bare-identifier adverb (`token gap:spacer {...}`): the adverb name is
        // itself the candidate identity. Look only inside the last `::` segment
        // so a package-qualified proto name is not mistaken for an adverb.
        let last_seg = crate::qualified::last_segment(Symbol::intern(name)).as_str();
        let (_, adverb) = last_seg.split_once(':')?;
        if adverb.is_empty()
            || !adverb
                .chars()
                .all(|c| c.is_alphanumeric() || c == '_' || c == '-')
        {
            return None;
        }
        Some(adverb.to_string())
    }

    /// Whether a regex pattern holds a code atom (`{ … }`, `<?{ … }>`,
    /// `:my …;`) anywhere at its own capture level, nested groups and
    /// alternatives included. A search that must run the pattern's code (and
    /// so its side effects) takes the capturing engine path for it: `.comb`
    /// on `/[ a { $n++ } | b ]/` skipped the block when only the top-level
    /// tokens were checked (#18529).
    // Cost: O(1) after the first call for a pattern (the parse and the answer
    // are memoized); O(p) on the first, p = pattern atoms.
    pub(crate) fn pattern_runs_code(&self, pattern: &str) -> bool {
        self.parse_regex(pattern)
            .is_some_and(|parsed| super::regex_helpers::pattern_contains_code(&parsed))
    }

    /// Compute the declarative prefix match length against actual input text:
    /// how far the candidate matches using only its *declarative* atoms.
    ///
    /// Rakudo builds its LTM NFA from the declarative prefix and never *executes*
    /// anything while doing so. Measuring a length must therefore never run a code
    /// atom, or every candidate measurement duplicates that candidate's side
    /// effects (ADR-0009).
    ///
    /// The two kinds of code atom differ, per `roast/S05-grammar/protoregex.t`:
    /// `<?{ … }>` / `<!{ … }>` do **not** terminate the prefix (the NFA treats them
    /// as a zero-width pass and keeps measuring past them, so `a <?{1}> .+` has
    /// prefix `a .+`), while a plain `{ … }` block **does** (`a {} .+` has prefix
    /// `a`). Neither is run.
    ///
    /// Measured by the pattern's NFA (ADR-0125, `ltm_prefix_len_at`), from
    /// the start of `text`, in the current package. The NFA inlines the
    /// subrules the pattern calls, so a code atom nested inside one
    /// (`token TOP { <item> }` where `item` holds the assertion) is seen too.
    ///
    /// Returns `(len, stopped)`. The flag matters because a `None` length means
    /// two different things. With `false`, the measurement ran to the end and
    /// `None` is real evidence the candidate cannot match — the caller may drop
    /// it. With `true`, the measurement was cut short, so a `None` proves
    /// nothing about whether the real match would succeed and the candidate
    /// must be kept for the real match to judge. A pattern that does not parse
    /// is `(None, true)`: the real match reports it.
    // Cost: one parse (memoized) plus `ltm_prefix_len_at`.
    pub(crate) fn declarative_prefix_match_len(
        &mut self,
        pattern: &str,
        text: &str,
    ) -> (Option<usize>, bool) {
        let Some(parsed) = self.parse_regex(pattern) else {
            return (None, true);
        };
        let target = MatchTarget::new(text);
        let _target_scope = super::regex_helpers::MatchTargetScope::enter(target.clone());
        let pkg = self.current_package_sym();
        self.ltm_prefix_len_at(&parsed, target.chars(), 0, pkg)
    }

    pub(in crate::runtime) fn instantiate_token_pattern(
        def: &FunctionDef,
        pattern: &str,
    ) -> String {
        let bound = crate::runtime::lexical_tokens::bind_lexical_subrule_refs(def, pattern);
        let pattern = bound.as_deref().unwrap_or(pattern);
        let Some(sym) = Self::extract_sym_adverb(&def.name.resolve()) else {
            return pattern.to_string();
        };
        let escaped = Self::regex_escape_literal(&sym);
        // `<sym>` is a *named capture* of the literal in Rakudo
        // (`QAST::Regex(:rxtype<subcapture>, :name<sym>, literal)`), not a bare
        // literal splice: the match must expose `$<sym>`. Unlike a written
        // `$<sym>=[...]` alias, which ends the leading-literal region (ADR-0022
        // §4.3), rakudo 2026.11 gives an unquantified `<sym>` its literal's
        // `litlen` credit: with `token v:sym<cc> { <-[/]>+ }` declared first,
        // `token v:sym<ab> { <sym> }` wins the prefix tie, as `'ab'` does, and
        // `$<sym>=[ab]` / `<sym>+` do not (#20876). The expansion's capture name
        // carries `SYM_LITERAL_CAPTURE_MARK` so the parsed token knows it is this
        // capture. Wrapping in a group also makes `<sym>+` quantify the whole
        // symbol rather than only its last character.
        // `<.sym>` is the non-capturing form, so it keeps litlen credit too.
        Self::replace_sym_assertions(pattern, &escaped)
    }

    /// Replace the `<sym>` / `<.sym>` / `<alias=.sym>` assertions in
    /// `pattern`, skipping an occurrence that is preceded by `$` — that is the
    /// *name* half of a `$<sym>=[...]` named capture, not an assertion.
    /// Skipping it keeps this substitution idempotent (its own `<sym>` capture
    /// output survives a second pass unharmed) and lets a hand-written
    /// `$<sym>=[...]` through, as Rakudo does.
    ///
    /// `<alias=.sym>` calls the candidate's `sym` under another name
    /// (`<option=.sym>`, #20763): it captures the literal as `$<alias>`.
    // Cost: O(p * a), p = pattern bytes, a = assertions replaced.
    fn replace_sym_assertions(pattern: &str, escaped: &str) -> String {
        let mut out = String::with_capacity(pattern.len());
        let mut rest = pattern;
        while let Some((idx, tag_len, form)) = Self::next_sym_assertion(rest) {
            out.push_str(&rest[..idx]);
            match form {
                _ if rest[..idx].ends_with('$') => out.push_str(&rest[idx..idx + tag_len]),
                SymAssertion::Dotted => {
                    out.push('[');
                    out.push_str(escaped);
                    out.push(']');
                }
                SymAssertion::Capture => {
                    out.push_str("$<sym");
                    out.push(crate::runtime::regex_parse_core::SYM_LITERAL_CAPTURE_MARK);
                    out.push_str(">=[");
                    out.push_str(escaped);
                    out.push(']');
                }
                SymAssertion::Aliased(alias) => {
                    out.push_str("$<");
                    out.push_str(alias);
                    out.push_str(">=[");
                    out.push_str(escaped);
                    out.push(']');
                }
            }
            rest = &rest[idx + tag_len..];
        }
        out.push_str(rest);
        out
    }

    /// The first `<sym>`, `<.sym>` or `<alias=.sym>` in `text`: its byte
    /// offset, its length and which form it is.
    // Cost: O(t), t = bytes of `text`.
    fn next_sym_assertion(text: &str) -> Option<(usize, usize, SymAssertion<'_>)> {
        let plain = text.find("<sym>").map(|i| (i, "<sym>".len(), SymAssertion::Capture));
        let dotted = text
            .find("<.sym>")
            .map(|i| (i, "<.sym>".len(), SymAssertion::Dotted));
        let mut aliased = None;
        let mut from = 0;
        while let Some(rel) = text[from..].find("=.sym>") {
            let eq = from + rel;
            let head = &text[..eq];
            let alias_start = head
                .rfind(|c: char| !(c.is_alphanumeric() || c == '_' || c == '-'))
                .map_or(0, |i| i + 1);
            let alias = &head[alias_start..];
            if alias_start > 0
                && head[..alias_start].ends_with('<')
                && alias.starts_with(|c: char| c.is_alphabetic() || c == '_')
            {
                let start = alias_start - 1;
                aliased = Some((
                    start,
                    eq + "=.sym>".len() - start,
                    SymAssertion::Aliased(alias),
                ));
                break;
            }
            from = eq + 1;
        }
        [plain, dotted, aliased].into_iter().flatten().min_by_key(|(i, _, _)| *i)
    }

    pub(crate) fn token_pattern_from_def(def: &FunctionDef) -> Option<String> {
        let expr = match def.body.last() {
            Some(Stmt::Expr(e)) | Some(Stmt::Return(e)) => e,
            _ => return None,
        };
        let v = expr.constant_value()?;
        match v.view() {
            ValueView::Regex(p) => Some(Self::instantiate_token_pattern(def, &p)),
            ValueView::Str(s) => Some(Self::instantiate_token_pattern(def, &s)),
            _ => None,
        }
    }

    /// Like [`Self::collect_token_patterns_for_scope`], but deduplicating by
    /// candidate identity (`None` for the exact token, `Some(sym)` for a proto
    /// candidate) across successive calls via `seen`, so an MRO walk merges
    /// proto candidates from every class while a same-identity redefinition in
    /// a more-derived class overrides its ancestor's.
    fn collect_token_patterns_for_scope_dedup(
        &self,
        scope: &str,
        name: &str,
        out: &mut Vec<(String, Symbol, Symbol, Option<String>)>,
        seen: &mut std::collections::HashSet<Option<String>>,
    ) {
        // Dedupe against ancestors only: multi candidates within ONE scope
        // legitimately share a sym key and must all be kept.
        let seen_before = seen.clone();
        let before = out.len();
        self.collect_token_patterns_for_scope(scope, name, out);
        let mut idx = before;
        while idx < out.len() {
            if seen_before.contains(&out[idx].3) {
                out.remove(idx);
            } else {
                seen.insert(out[idx].3.clone());
                idx += 1;
            }
        }
    }

    /// Collect static token patterns for a given scope.
    /// Returns (pattern, dispatch package, declaration package, sym_key).
    pub(super) fn collect_token_patterns_for_scope(
        &self,
        scope: &str,
        name: &str,
        out: &mut Vec<(String, Symbol, Symbol, Option<String>)>,
    ) {
        let exact_key = crate::qualified::qualified(Symbol::intern(scope), Symbol::intern(name));
        if let Some(defs) = self.types.routines().token_defs.get(&exact_key) {
            for def in defs {
                if let Some(p) = Self::token_pattern_from_def(def) {
                    out.push((p, def.package, def.package, None));
                }
            }
        }
        for &key in self.types.proto_variant_keys_sorted(exact_key.as_str()).iter() {
            let sym_val = Self::extract_variant_ident(key.as_str());
            if let Some(defs) = self.types.routines().token_defs.get(&key) {
                for def in defs {
                    if let Some(p) = Self::token_pattern_from_def(def) {
                        out.push((p, def.package, def.package, sym_val.clone()));
                    }
                }
            }
        }
    }

    /// Package prefixes a `::`-qualified subrule name may be written relative
    /// to. `<Schema::Core::element>` inside `module YAMLish` names
    /// `YAMLish::Schema::Core::element`, so the name as written has to be tried
    /// under the matching package and the current package (and their enclosing
    /// scopes) before it counts as unresolvable.
    pub(super) fn qualified_name_scopes(&self, pkg: Symbol) -> Vec<Symbol> {
        let mut scopes: Vec<Symbol> = Vec::new();
        for base in [pkg, self.current_package_sym()] {
            for scope in crate::qualified::package_ancestors(base) {
                if scope == crate::symbol::wk::global_package() {
                    break;
                }
                if !scopes.contains(&scope) {
                    scopes.push(scope);
                }
            }
        }
        scopes
    }

    pub(crate) fn resolve_token_patterns_static_in_pkg(
        &self,
        name: &str,
        pkg: Symbol,
    ) -> Vec<(String, Symbol, Symbol, Option<String>)> {
        let name_sym = Symbol::intern(name);
        if crate::qualified::is_qualified(name_sym) {
            let mut out = self.collect_qualified_token_patterns(name_sym);
            for scope in self.qualified_name_scopes(pkg) {
                if !out.is_empty() {
                    break;
                }
                out = self
                    .collect_qualified_token_patterns(crate::qualified::qualified(scope, name_sym));
            }
            return out;
        }
        self.resolve_unqualified_token_patterns_in_pkg(name, pkg)
    }

    /// Whether `name` is a proto token or proto rule visible from a regex
    /// compiled in `pkg`.  The regex matcher uses this to distinguish a real
    /// unknown method from an intentionally candidate-less proto declaration.
    ///
    /// The ordinary `has_proto_token` query follows the interpreter's current
    /// package. Regex matching may be evaluating a subrule while that package
    /// is temporarily different, so unknown-method diagnostics must use the
    /// regex's package context instead. A proto with no concrete candidates is
    /// still a valid failing subrule, not an unknown method.
    pub(crate) fn has_proto_token_in_pkg(&self, name: &str, pkg: Symbol) -> bool {
        let name_sym = Symbol::intern(name);
        if crate::qualified::is_qualified(name_sym) {
            let identity = self.qualified_token_identity(name_sym);
            let name = identity.as_str();
            return self.types.routines().proto_tokens.contains(name)
                || self.types.routines().has_proto("", name);
        }
        for scope in self.qualified_name_scopes(pkg) {
            for owner in self.types.mro_readonly(scope.as_str()) {
                let token_marker =
                    crate::runtime::dispatch_key::with_qualified(&owner, name, |key| {
                        self.types.routines().proto_tokens.contains(key)
                    });
                if token_marker || self.types.routines().has_proto(&owner, name) {
                    return true;
                }
            }
        }
        crate::runtime::dispatch_key::with_qualified("GLOBAL", name, |key| {
            self.types.routines().proto_tokens.contains(key)
        })
    }

    /// The `<Pkg::rule>` half of [`Self::resolve_token_patterns_static_in_pkg`].
    fn collect_qualified_token_patterns(
        &self,
        name: Symbol,
    ) -> Vec<(String, Symbol, Symbol, Option<String>)> {
        let name = self.qualified_token_identity(name);
        let mut out = Vec::new();
        // Callers pass a qualified name, so the split always succeeds.
        if let Some((qual_pkg_sym, token_name)) = crate::qualified::split_qualified(name) {
            let (qual_pkg, token_name) = (qual_pkg_sym.as_str(), token_name.as_str());
            self.collect_token_patterns_for_scope(qual_pkg, token_name, &mut out);
            // Walk the MRO for qualified names, merging proto candidates from
            // every ancestor (dedup by sym identity, derived-first).
            let mut seen: std::collections::HashSet<Option<String>> =
                out.iter().map(|e| e.3.clone()).collect();
            let own = out.len();
            for ancestor in self.types.mro_readonly(qual_pkg) {
                if ancestor == qual_pkg {
                    continue;
                }
                self.collect_token_patterns_for_scope_dedup(
                    &ancestor, token_name, &mut out, &mut seen,
                );
            }
            // Ancestors dispatch nested calls through the receiver's MRO;
            // their declaration package remains unchanged for embedded code.
            for entry in out.iter_mut().skip(own) {
                entry.1 = qual_pkg_sym;
            }
        }
        out
    }

    fn resolve_unqualified_token_patterns_in_pkg(
        &self,
        name: &str,
        pkg: Symbol,
    ) -> Vec<(String, Symbol, Symbol, Option<String>)> {
        let mut out = Vec::new();
        if !pkg.is_empty() {
            // Walk the MRO of pkg, merging proto candidates from every class:
            // a derived grammar adding `rule statement:sym<repeat>` keeps the
            // base grammar's candidates (advent2009-day24).
            let mut seen: std::collections::HashSet<Option<String>> =
                std::collections::HashSet::new();
            let mut own = None;
            for scope in self.types.mro_readonly(pkg.as_str()) {
                if scope.as_str() != pkg.as_str() && own.is_none() {
                    own = Some(out.len());
                }
                // The package's own body-lexical rule comes before its rules
                // of that name (`crate::runtime::lexical_tokens`). A composed
                // role's or a parent's lexical is not in scope of the other
                // rules: their `<name>` reaches it through the bound reference
                // (`bind_lexical_subrule_refs`), and only the fallback below.
                if scope.as_str() == pkg.as_str()
                    && crate::runtime::lexical_tokens::lexical_is_packages_own(&scope, name)
                {
                    self.collect_lexical_token_patterns(&scope, name, &mut out, &mut seen);
                }
                self.collect_token_patterns_for_scope_dedup(&scope, name, &mut out, &mut seen);
            }
            // Ancestors dispatch virtually; their declaration package stays put.
            let own = own.unwrap_or(out.len());
            for entry in out.iter_mut().skip(own) {
                entry.1 = pkg;
            }
            if !out.is_empty() {
                return out;
            }
            // No rule of the name anywhere: an ancestor's lexical, for a
            // reference the binding does not rewrite (a char-class item).
            let lexical_ancestors = if crate::runtime::lexical_tokens::lexical_tokens_exist() {
                self.types.mro_readonly(pkg.as_str())
            } else {
                Vec::new()
            };
            for scope in lexical_ancestors.iter().skip(1) {
                self.collect_lexical_token_patterns(scope, name, &mut out, &mut seen);
                if !out.is_empty() {
                    return out;
                }
            }
            // A nested role/class sees token declarations from its enclosing
            // package. Namespace nesting is lexical visibility, but it is not
            // represented in an MRO: `my regex nr` declared in `X` is stored
            // as `X::nr`, while a role method resolves in `X::RR`.
            for scope in crate::qualified::package_ancestors(pkg).skip(1) {
                self.collect_lexical_token_patterns(scope.as_str(), name, &mut out, &mut seen);
                if out.is_empty() {
                    self.collect_token_patterns_for_scope(scope.as_str(), name, &mut out);
                }
                if !out.is_empty() {
                    return out;
                }
            }
        }
        self.collect_token_patterns_for_scope("GLOBAL", name, &mut out);
        out
    }

    /// The parsed shape of a named atom, shared with the structural parser.
    // Cost: O(n) on the first spelling, n = atom text length; O(1) expected on a hit.
    pub(crate) fn parse_named_regex_lookup_spec(name: &str) -> std::sync::Arc<NamedRegexLookupSpec> {
        crate::regex_named_lookup::parse_named_regex_lookup_spec(name)
    }

    pub(super) fn make_regex_eval_env(&self, caps: &RegexCaptures) -> Env {
        let mut env = self.env.clone();
        for (key, value) in Self::regex_capture_env_entries(caps) {
            env.insert(key, value);
        }
        // In-regex `:my`/`:let` lexicals, so an expression evaluated mid-match —
        // a subrule argument `<sequence($new-indent)>`, a `<{ … }>` interpolation,
        // a dynamic quantifier — reads the value the regex computed rather than an
        // outer variable of the same name (or nothing at all).
        for (k, v) in caps.regex_vars() {
            env.insert(k.clone(), v.clone());
        }
        env
    }

    /// The name-keyed view of the captures made so far that code run
    /// mid-match reads: each positional capture's text under its index
    /// (`$0`), the list of them under `/`, and each named capture's text (or
    /// texts) under `<name>` (`$<name>`).
    // Cost: O(c + t), c = captures, t = their total text length.
    pub(super) fn regex_capture_env_entries(caps: &RegexCaptures) -> Vec<(String, Value)> {
        // Mid-match capture texts derive from the engine-scope subject
        // (ADR-0016 P4); the live accumulator's own `target` is unset.
        let live_target = super::regex_helpers::current_match_target();
        let slot_text = |from: usize, to: usize| -> String {
            live_target
                .as_ref()
                .map(|t| t.span_str(from, to))
                .unwrap_or_default()
        };
        let mut entries = Vec::with_capacity(caps.positional.len() + caps.named.len() + 1);
        for (i, slot) in caps.positional.iter().enumerate() {
            entries.push((i.to_string(), Value::str(slot_text(slot.from, slot.to))));
        }
        let match_list: Vec<Value> = caps
            .positional
            .iter()
            .map(|s| Value::str(slot_text(s.from, s.to)))
            .collect();
        entries.push(("/".to_string(), Value::array(match_list)));
        for (k, v) in &caps.named {
            let mut texts: Vec<String> = v.nodes.iter().map(|n| slot_text(n.from, n.to)).collect();
            let value = if texts.len() == 1 {
                Value::str(texts.pop().unwrap_or_default())
            } else {
                Value::array(texts.into_iter().map(Value::str).collect())
            };
            entries.push((format!("<{}>", k), value));
        }
        entries
    }

    /// Evaluate a list of regex argument expressions, flattening any Slip
    /// values produced by the `|` prefix. Returns `None` if any argument
    /// fails to evaluate.
    pub(in crate::runtime) fn eval_regex_arg_list(
        &mut self,
        exprs: &[String],
        caps: &RegexCaptures,
    ) -> Option<Vec<Value>> {
        if let Some(values) = self.eval_regex_arg_list_simple(exprs, caps) {
            return Some(values);
        }
        // Compile the complete argument list as a Capture, exactly as an
        // ordinary call does. Evaluating arguments as isolated expressions and
        // converting every Pair with a string key loses positional Pair data.
        let source = format!("\\({})", exprs.join(", "));
        let value = self.eval_regex_expr_value(&source, caps)?;
        let ValueView::Capture { positional, named } = value.view() else {
            return None;
        };
        let mut out = positional.to_vec();
        out.extend(named.iter().map(|(key, value)| Value::pair(key.clone(), value.clone())));
        Some(out)
    }

    /// The value of `stmts` when it is a single constant expression, `None`
    /// otherwise.
    ///
    /// `parse_regex_code_cached` wraps the source in `(...)`, so a literal
    /// argument arrives as `[SetLine(n), Expr(Grouped(Literal(v)))]`. The
    /// compiler turns exactly that shape into one `LoadConst` (`Grouped` is a
    /// transparent wrapper), so returning `v` here is what running it would
    /// produce — with no env, no package and no interpreter to build.
    ///
    /// Deliberately narrow: only the scalar value kinds a literal token can
    /// produce. The one `Expr::Literal` the compiler does *not* treat as a
    /// constant is a code-bearing regex, which loads as a closure over its
    /// enclosing scope ([`crate::opcode::OpCode::LoadRegexClosure`]); keeping
    /// the list positive means a new `Value` kind has to be admitted here
    /// explicitly rather than inherited by accident.
    pub(super) fn constant_stmt_value(stmts: &[crate::ast::Stmt]) -> Option<Value> {
        let mut found: Option<Value> = None;
        for stmt in stmts {
            match stmt {
                crate::ast::Stmt::SetLine(..) => {}
                crate::ast::Stmt::Expr(expr) if found.is_none() => {
                    let mut inner = expr;
                    while let crate::ast::Expr::Grouped(g) = inner {
                        inner = g;
                    }
                    found = Some(inner.constant_value()?);
                }
                _ => return None,
            }
        }
        let v = found?;
        Self::is_plain_scalar_value(&v).then_some(v)
    }

    pub(in crate::runtime) fn eval_regex_expr_value(
        &mut self,
        expr_src: &str,
        caps: &RegexCaptures,
    ) -> Option<Value> {
        let trimmed = expr_src.trim();
        if let Some(name) = Self::bare_scalar_var_name(trimmed) {
            // Read the two candidate keys directly instead of materializing the
            // whole evaluation env (`make_regex_eval_env`) for them: `name` is
            // an identifier, so it collides with none of the capture keys that
            // env layers on top, which leaves exactly the in-regex lexicals
            // (`regex_vars`, first) and the caller's env. `trimmed` is `$name`,
            // kept as the second probe because an in-regex `:my $x` is filed
            // under its sigil-ful spelling.
            let lookup = |k: &str| {
                caps.regex_vars()
                    .get(k)
                    .or_else(|| self.env.get(k))
                    .cloned()
            };
            super::regex_arg_purity::note_named_read(name);
            return lookup(name)
                .or_else(|| lookup(trimmed))
                .or(Some(Value::NIL));
        }
        let source = format!("({expr_src});");
        let (stmts, id) = self.parse_regex_code_cached_with_id(&source)?;
        // A constant argument (`<element($indent, 0)>`'s `0`, an
        // `<.indent-panic: …, "map">` message) is its own value: nothing in it
        // can read the env, the captures or the package, so it needs neither an
        // evaluation env nor a scratch interpreter. Those two together are
        // ~107k instructions per call, and a YAMLish parse takes this path 811
        // times for arguments that are all literals
        // ([#7576](https://github.com/tokuhirom/mutsu/issues/7576)).
        if let Some(v) = Self::constant_stmt_value(&stmts) {
            return Some(v);
        }
        // Anything else runs arbitrary Raku against the caller's env and the
        // live captures; its reads cannot be attributed, so a
        // parameterized-subrule resolution that reaches here is not a function
        // of its memo key.
        super::regex_arg_purity::note_opaque_read();
        // Inside an inline `[ ... ]` / `||` level the captures the enclosing
        // regex already took are visible too, as they are to an embedded
        // `{ ... }` (`<name> [ <.panic: "dup $<name>"> || ... ]`).
        let view;
        let caps = if caps.outer_backref().is_some() {
            view = caps.inline_capture_view();
            &view
        } else {
            caps
        };
        let env = self.make_regex_eval_env(caps);
        // The expression may assign to a caller lexical (`<x($c++)>`). The
        // swapped-in env is dropped afterwards, so carry those writes out the
        // way an assertion body's are: read each reported name's new value
        // before the env goes back, then publish it to the caller's env and
        // compiled slots.
        let mut free_var_writes: Vec<String> = Vec::new();
        let (result, updated) = self.run_regex_sub_eval(env, None, |interp| {
            let saved_in_block =
                std::mem::replace(&mut interp.regex_state.in_regex_code_block, true);
            let r =
                interp.eval_block_value_cached_reporting_writes(&stmts, id, &mut free_var_writes);
            interp.regex_state.in_regex_code_block = saved_in_block;
            let pkg = interp.current_package_sym();
            let updated: Vec<(String, Value)> = free_var_writes
                .iter()
                .filter_map(|n| {
                    let bare = Self::strip_regex_pkg_prefix(&pkg, n);
                    interp.env.get(bare).map(|v| (bare.to_string(), v.clone()))
                })
                .collect();
            (r, updated)
        });
        let mut names: Vec<String> = Vec::new();
        for (name, v) in updated {
            if caps.regex_vars().contains_key(&name) {
                continue;
            }
            // A cell the evaluation gave a closure's captured variable
            // (`eval_block_value_cached_reporting_writes`) becomes the caller
            // variable's binding, so the closure, which may run later (passed
            // on as a rule argument), keeps writing the caller's variable.
            self.env.insert(name.clone(), v);
            names.push(name);
        }
        self.writeback_assertion_free_var_writes(&names, &[]);
        match result {
            Ok(v) => Some(v),
            Err(e) => {
                // An exception or non-local return from a subrule argument
                // leaves the match, as one in embedded code does.
                self.park_regex_code_error(e);
                None
            }
        }
    }
}

/// The spelling of a `sym` assertion in a proto candidate's body.
enum SymAssertion<'a> {
    /// `<sym>`: captures the literal as `$<sym>`.
    Capture,
    /// `<.sym>`: matches the literal without capturing it.
    Dotted,
    /// `<alias=.sym>`: captures the literal as `$<alias>`.
    Aliased(&'a str),
}
