//! `<&$re>` / `<&re>` — a subrule reference that names a *lexical* holding a
//! Regex value, rather than a rule in the grammar's registry.
//!
//! An anonymous declarator term (`token ($x) { … }`) produces a Regex value
//! with nowhere to register itself, so the only way to call it is through the
//! variable it was stored in:
//!
//! ```raku
//! my &tokenized = $hg.tokenize();      # returns `token ( Str:D $text ) { … }`
//! say so 'bαг' ~~ / <&tokenized: 'bar'> /;
//! ```
//!
//! The registry-backed path cannot serve that: there is no `token_defs` entry
//! to resolve, and the parameters live on the *value*
//! ([`Value::regex_signature`]). This module is the fallback the subrule
//! dispatcher consults when the registry lookup would come up empty — it finds
//! the lexical, binds the call's arguments to the value's signature, and hands
//! back an instantiated pattern in exactly the shape
//! `resolve_named_regex_candidates_in_pkg` produces for a named rule.
//!
//! The resolution reads the caller's lexical scope, so it is deliberately
//! *not* memoized: two calls of the same spelling in two scopes are two
//! different regexes.

use super::super::*;
use super::regex_helpers::NamedRegexLookupSpec;
use crate::symbol::Symbol;

impl Interpreter {

    /// The Regex value this reference resolves to, or `None` when it does not
    /// name a lexical Regex — or when a registry rule of the same name exists,
    /// which wins and keeps every existing `<&rule>` reference on its current
    /// path. The single decision point: both the candidate resolution and the
    /// closure-scope install must agree on whether the lexical is in play.
    fn resolve_lexical_regex(&mut self, spec: &NamedRegexLookupSpec, pkg: Symbol) -> Option<Value> {
        if !may_name_lexical_regex(spec) {
            return None;
        }
        if spec.lookup_name.starts_with('{') {
            return self.eval_alias_code_regex(&spec.lookup_name);
        }
        let value = self.lookup_lexical_regex(spec)?;
        // An aliased `$var` names the variable, never a rule.
        if spec.interp_call.is_some() {
            return Some(value);
        }
        self.resolve_token_patterns_static_in_pkg(spec.lookup_name.trim_start_matches('$'), pkg)
            .is_empty()
            .then_some(value)
    }

    /// The lexical this reference names, when it holds a Regex. Reads exactly
    /// the env key the reference's sigil implies (see
    /// [`crate::value::RegexClosure`] for the keying convention).
    ///
    /// With `str_is_pattern`, a Str value is a pattern, as for `<{ code }>`:
    /// an alias call `<a=$s>` interpolates it (#10673). A `<&$s>` call does
    /// not -- rakudo refuses to call a Str. An aliased `$var` atom
    /// (`spec.interp_call`) matches any value, as its interpolation would
    /// (`Interpreter::interp_call_value`).
    fn lookup_lexical_regex(&self, spec: &NamedRegexLookupSpec) -> Option<Value> {
        let lookup_name = spec.lookup_name.as_str();
        let str_is_pattern = !spec.token_lookup;
        let bare = lookup_name.trim_start_matches(['&', '$']);
        // `$*dyn` is filed under its twigil-ful name (`*dyn`), which the
        // sigil-less scalar key below already spells.
        if bare.is_empty() {
            return None;
        }
        // Exactly the binding the reference spells, as raku resolves it:
        // `<&x>` is the `&x` routine lexical and `<&$x>` the `$x` scalar (a
        // scalar is keyed sigil-less in `env`). Accepting either for either
        // would make `<&$x>` find a `my &x`, which raku rejects outright.
        let key = if lookup_name.starts_with('$') {
            bare.to_string()
        } else {
            format!("&{bare}")
        };
        if let Some(case) = spec.interp_call {
            // Where the `VarInterp` atom reads it: the scalar's env key, its
            // sigiled spelling, or an imported `constant`.
            let value = self
                .env
                .get(bare)
                .or_else(|| self.env.get(lookup_name))
                .cloned()
                .or_else(|| self.regex_package_chain_var_fallback(lookup_name))?
                .into_deref();
            return Some(crate::runtime::regex::regex_alias_var_call::interp_call_value(value, case));
        }
        let value = match self.env.get(&key) {
            Some(value) => value.clone().into_deref().without_regex_roles(),
            // `<&name>` in a method of a class whose body declares
            // `my regex name` (#21432).
            None if !lookup_name.starts_with('$') => return self.frame_lexical_regex(bare),
            None => return None,
        };
        match value.view() {
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => Some(value),
            // `my &c = &re` / a `&class` parameter bound to a `my regex`:
            // the `&re` reference captured that declaration's Regex value
            // (`Value::routine_token_capture`), which is what `<&c>` calls.
            ValueView::Routine {
                is_regex: true,
                captured_regex: Some(regex),
                ..
            } => Some((**regex).clone()),
            ValueView::Str(s) if str_is_pattern => Some(Value::regex(s.to_string())),
            _ => None,
        }
    }

    /// The Regex a `<name={ code }>` alias matches: `code` run at match time,
    /// in the caller's env (where a rule's `$*` parameters are bound for its
    /// match window). A Str result is a pattern, as for `<{ code }>`.
    // Cost: one run of `code` (its parse is cached by text).
    fn eval_alias_code_regex(&mut self, block: &str) -> Option<Value> {
        // The code's result depends on the live env, which no memo key carries.
        super::regex_arg_purity::note_opaque_read();
        let code = block.strip_prefix('{')?.strip_suffix('}')?;
        let (stmts, id) = self.parse_regex_code_cached_with_id(code)?;
        let env = self.env.clone();
        let value = match self.run_regex_sub_eval(env, None, |interp| {
            interp.eval_block_value_cached(&stmts, id)
        }) {
            Ok(v) => v,
            Err(e) => {
                self.park_regex_code_error(e);
                return None;
            }
        }
        .into_deref();
        // A List that reifies as it is read (`@(... .grep(...))`, the `.list`
        // of a not-yet-run `.map`/`.grep`, #21063) is read whole first.
        let value = match value.view() {
            ValueView::Seq(body) => match self.reify_seq_body(&body) {
                Ok(items) => Value::array(items),
                Err(e) => {
                    self.park_regex_code_error(e);
                    return None;
                }
            },
            _ => value.without_regex_roles(),
        };
        // A wrapped regex is a call of itself, which runs the wrappers.
        let value = if self.regex_value_is_wrapped(&value) {
            self.interpolated_regex_value(value)
        } else {
            value
        };
        match value.view() {
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => Some(value),
            ValueView::Routine {
                is_regex: true,
                captured_regex: Some(regex),
                ..
            } => Some((**regex).clone()),
            ValueView::Str(s) => self
                .admits_regex_source(&s)
                .then(|| Value::regex(s.to_string())),
            // `<x=@(@w)>` / `<x={ @w }>`: an array is an alternation of its
            // elements, each a pattern; an empty one never matches.
            ValueView::Array(..) => {
                // A regex that is more than its source is called by a name
                // that the pattern's scope binds.
                let (list, scope) = match self.regexes_by_reference(&value) {
                    Some((list, scope)) => (list, Some(scope)),
                    None => (value.clone(), None),
                };
                if !self.admits_regex_sources(&list) {
                    return None;
                }
                let pattern = alternation_pattern(
                    list.as_list_items().unwrap_or_default().iter().map(|elt| match elt.view() {
                        ValueView::Regex(pat) => pat.to_string(),
                        ValueView::RegexWithAdverbs(a) => a.pattern.to_string(),
                        _ => elt.to_string_value(),
                    }),
                );
                Some(Value::regex_closure(std::sync::Arc::new(pattern), scope, None, None, None, None))
            }
            _ => None,
        }
    }


    /// Whether this reference actually resolves to a caller-scope Regex.
    /// Unqualified names are eligible for the lexical fallback because
    /// `my regex name` uses that spelling, but a normal package token/rule
    /// must still remain eligible for regex prefilter analysis.
    pub(super) fn lexical_regex_is_in_scope(&self, spec: &NamedRegexLookupSpec) -> bool {
        may_name_lexical_regex(spec)
            && self
                .lookup_lexical_regex(spec)
                .is_some()
    }

    /// Candidates for a `<&lexical(args)>` reference, or `None` when it does
    /// not resolve to one (see [`Interpreter::resolve_lexical_regex`]).
    pub(super) fn lexical_regex_subrule_candidates(
        &mut self,
        spec: &NamedRegexLookupSpec,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> Option<std::sync::Arc<super::regex_token_candidates::TokenCandidates>> {
        let value = self.resolve_lexical_regex(spec, pkg);
        // `<x=$s>`: the string in `$s` is regex source.
        let refused = value.is_some()
            && spec.interp_call.is_none()
            && spec.lookup_name.strip_prefix('$').is_some_and(|name| {
                self.env.get(name).is_some_and(|held| {
                    let held = held.clone().into_deref();
                    matches!(held.view(), ValueView::Str(_))
                        && !self.admits_regex_source(&held.to_string_value())
                })
            });
        let pattern = match value {
            Some(value) if !refused => self.instantiate_regex_value_with_args(&value, arg_values),
            _ => None,
        };
        if pattern.is_none()
            && super::super::regex_parse::PENDING_REGEX_ERROR.with(|error| error.borrow().is_some())
        {
            return Some(std::sync::Arc::new(
                super::regex_token_candidates::TokenCandidates::new(Vec::new()),
            ));
        }
        let pattern = pattern?;
        let parsed = self.parse_candidate_in_pkg(&pattern, pkg, pkg)?;
        Some(std::sync::Arc::new(
            super::regex_token_candidates::TokenCandidates::new(vec![(parsed, pkg, pkg, None)]),
        ))
    }

    /// Put the defining scope of a `<&lexical>` reference's Regex value into
    /// the env for the duration of that subrule's resolve-and-match, returning
    /// the shadowed bindings for the caller to restore.
    ///
    /// A regex is a closure over the scope its literal was written in, and an
    /// anonymous declarator returned from a sub (HomoGlypher's `tokenize`)
    /// reads that scope from its `<?{ … }>` code blocks — which run inline, in
    /// this env, where the cursor reaches them. The value carries the snapshot
    /// ([`Value::regex_closure_scope`]); only splicing the pattern text in, as
    /// the resolution does, would leave those names unbound at match time.
    pub(in crate::runtime) fn install_lexical_regex_closure_scope(
        &mut self,
        spec: &NamedRegexLookupSpec,
        pkg: Symbol,
    ) -> Option<super::regex_dynparams::SavedDynParams> {
        let scope = self
            .resolve_lexical_regex(spec, pkg)?
            .regex_closure_scope()?;
        self.install_regex_closure_scope_map(&scope)
    }

    /// Bind the captured lexicals `scope` of a Regex value in the env for its
    /// match, returning the shadowed bindings for the caller to restore
    /// (`restore_subrule_dynamic_params`).
    // Cost: O(s), s = the captured lexicals.
    pub(in crate::runtime) fn install_regex_closure_scope_map(
        &mut self,
        scope: &crate::value::ValueMap,
    ) -> Option<super::regex_dynparams::SavedDynParams> {
        let mut saved: super::regex_dynparams::SavedDynParams = Vec::with_capacity(scope.len());
        let qq_prefix = crate::meta_ns::MetaNs::RegexQq.prefix();
        for (key, value) in scope.iter() {
            // A `"..."` atom's qq thunk is bound as `regex_qq_install_value`
            // says (a constant body's result, else the thunk the atom runs
            // at match time); a constant one that throws is left out.
            let value = if key.starts_with(qq_prefix) {
                match self.regex_qq_install_value(key, value) {
                    Some(v) => v,
                    None => continue,
                }
            } else {
                value.clone()
            };
            saved.push((key.clone(), self.env.get(key).cloned()));
            self.env.insert(key.clone(), value);
        }
        (!saved.is_empty()).then_some(saved)
    }

    /// Bind `arg_values` to the signature a Regex value carries and render the
    /// resulting pattern. Mirrors the named-rule path
    /// (`resolve_one_token_pattern_with_args`): the parameters are bound over
    /// an isolated copy of the env (`run_regex_sub_eval`), then baked into the
    /// pattern's code blocks and interpolated into its text, because both run against the *caller's* env
    /// at match time and would otherwise never see them.
    pub(super) fn instantiate_regex_value_with_args(
        &mut self,
        value: &Value,
        arg_values: &[Value],
    ) -> Option<String> {
        let pattern = match value.view() {
            ValueView::Regex(pat) => pat.to_string(),
            ValueView::RegexWithAdverbs(a) => a.pattern.to_string(),
            _ => return None,
        };
        let signature = value.regex_signature();
        let param_defs: &[crate::ast::ParamDef] =
            signature.as_deref().map(Vec::as_slice).unwrap_or(&[]);
        if param_defs.is_empty() && arg_values.is_empty() {
            return Some(pattern);
        }
        // The instantiation depends on the caller's lexicals and on the
        // arguments, neither of which the subrule memo key carries.
        super::regex_arg_purity::note_opaque_read();
        let mut env = self.env.clone();
        // A regex is a closure over the scope its literal was written in; the
        // body of an anonymous declarator returned from a sub (HomoGlypher's
        // `tokenize`) routinely reads such a lexical.
        if let Some(scope) = value.regex_closure_scope() {
            for (key, captured) in scope.iter() {
                env.insert(key.clone(), captured.clone());
            }
        }
        self.run_regex_sub_eval(env, None, |interp| {
            let names: Vec<String> = param_defs.iter().map(|pd| pd.name.clone()).collect();
            if let Err(err) = interp.bind_function_args_values(param_defs, &names, arg_values) {
                super::regex_arg_purity::note_opaque_read();
                super::super::regex_parse::PENDING_REGEX_ERROR.with(|slot| {
                    *slot.borrow_mut() = Some(err);
                });
                return None;
            }
            let bare_names: Vec<String> = param_defs
                .iter()
                // A slurpy `*@x` is baked too, as the named-rule path does
                // (`resolve_one_token_pattern_with_args`).
                .filter(|pd| !pd.name.is_empty())
                .map(|pd| {
                    pd.name
                        .trim_start_matches([':', '@', '%', '&', '!', '.', '*'])
                        .to_string()
                })
                .collect();
            let pattern = interp.bake_bound_params_into_regex_code_blocks(&pattern, &bare_names);
            let pattern = interp.interpolate_bound_regex_scalars(&pattern);
            Some(interp.bake_bound_params_into_regex_arguments(&pattern, &bare_names))
        })
    }

    /// The `<&name>` spelling of a plain `<name>` reference when the executing
    /// routine's class body declares `my regex name` (#21432): rakudo's
    /// `<name>` calls a lexical `&name` before a method. Consulted only once
    /// the registry resolution came up empty, and never cached, since it reads
    /// the executing routine.
    ///
    /// A qualified `<In::rule>` is spelled with the type that the executing
    /// routine's package declares as `In` (#24286).
    // Cost: one relaxed load when no lexical rule exists; else as
    // `frame_lexical_regex`. A qualified name: as `frame_qualified_spec`.
    pub(super) fn frame_lexical_spec(
        &self,
        spec: &NamedRegexLookupSpec,
    ) -> Option<std::sync::Arc<NamedRegexLookupSpec>> {
        // A dotted `<.name>` is a method call: never a lexical (#22244).
        if spec.token_lookup
            || spec.interp_call.is_some()
            || spec.lookup_name.starts_with(['$', '{', '&', '.', ':'])
        {
            return None;
        }
        if crate::qualified::is_qualified(spec.lookup_sym) {
            return self.frame_qualified_spec(spec);
        }
        if spec.silent {
            return None;
        }
        self.frame_lexical_regex(&spec.lookup_name)?;
        let amp = crate::runtime::regex::regex_resolve::parse_named_regex_lookup_spec(&format!("&{}", spec.lookup_name));
        amp.token_lookup.then_some(amp)
    }

    /// [`Self::frame_qualified_spec`] ahead of the name as the registry has it,
    /// for a call that a regex literal makes rather than a rule of a grammar:
    /// the class's own `In` hides one declared around the class.
    // Cost: O(1) for a plain name; else O(m) for the ancestors of `pkg`, plus
    // `frame_qualified_spec`.
    pub(super) fn literal_qualified_spec(
        &self,
        spec: &NamedRegexLookupSpec,
        pkg: Symbol,
    ) -> Option<std::sync::Arc<NamedRegexLookupSpec>> {
        if spec.token_lookup
            || spec.interp_call.is_some()
            || !crate::qualified::is_qualified(spec.lookup_sym)
            || self
                .types
                .mro_readonly(pkg.as_str())
                .iter()
                .any(|class| class.as_str() == "Grammar")
        {
            return None;
        }
        self.frame_qualified_spec(spec)
    }

    /// `<In::rule>` in a regex literal of a routine whose package `P`, or one
    /// around it, declares the grammar `In`: the literal resolves its subrules
    /// in the match's package, so the name is looked for in the routine's. A
    /// literal matched elsewhere holds what `In` was where it was written.
    // Cost: O(d * m), d = the routine's package depth, m = the grammar's
    // ancestors, each a registry probe.
    fn frame_qualified_spec(
        &self,
        spec: &NamedRegexLookupSpec,
    ) -> Option<std::sync::Arc<NamedRegexLookupSpec>> {
        let (head, rest) = crate::qualified::split_first(spec.lookup_sym)?;
        let rest = Symbol::intern(rest);
        let held = match self.env.get(&Self::regex_type_key(head)).map(Value::view) {
            Some(ValueView::Package(identity)) => Some(identity),
            _ => None,
        };
        held.into_iter()
            .chain(self.frame_declared_types(Symbol::intern(head)))
            .find_map(|owner| {
                let named = self.qualified_token_identity(crate::qualified::qualified(owner, rest));
                (!self.collect_qualified_token_defs(named).is_empty()).then(|| {
                    std::sync::Arc::new(NamedRegexLookupSpec {
                        silent: false,
                        lookup_name: named.as_str().to_string(),
                        lookup_sym: named,
                        ..spec.clone()
                    })
                })
            })
    }

    /// The key under which a regex literal's captured scope holds the type `head`.
    // Cost: O(n), n = the name's length.
    pub(crate) fn regex_type_key(head: &str) -> String {
        crate::meta_ns::MetaNs::Pragma
            .key_for_str(&format!("regex-type {head}"))
            .resolve()
    }

    /// What `head` is in the packages around the executing routine, innermost
    /// first: the lexical type noted for the body of one
    /// (`note_package_lexical_type`), or the name under it.
    // Cost: O(d), d = the routine's package depth, one table probe each.
    pub(crate) fn frame_declared_types(&self, head: Symbol) -> Vec<Symbol> {
        let Some(frame) = self.routine_stack_top() else {
            return Vec::new();
        };
        let global = crate::symbol::wk::global_package();
        // A role's method runs in the class that composes the role, and names
        // what the role body declares.
        let role = match self.frame_fixture_value(crate::symbol::wk::role_decl()) {
            Some(role) => match role.view() {
                ValueView::Package(name) => Some(name),
                _ => None,
            },
            None => None,
        };
        let routines = self.types.routines();
        role.into_iter()
            .chain(crate::qualified::package_ancestors(frame.package))
            .take_while(|scope| *scope != global)
            .map(|scope| {
                let written = crate::qualified::qualified(scope, head);
                let noted = routines.token_lexical_types.get(&written);
                noted.copied().unwrap_or(written)
            })
            .collect()
    }
}

/// Could this subrule reference name a lexical Regex? `<&x…>` sets
/// `token_lookup`; `<&$x…>` additionally keeps the sigil on the name. A
/// pure string test, so the overwhelmingly common `<rule>` reference pays
/// nothing.
pub(super) fn may_name_lexical_regex(spec: &NamedRegexLookupSpec) -> bool {
    spec.token_lookup || spec.lookup_name.starts_with(['$', '{'])
}

/// `[a|b|…]` over already-rendered patterns; `<!>` for none.
// Cost: O(total pattern length).
fn alternation_pattern(patterns: impl Iterator<Item = String>) -> String {
    let patterns = patterns.collect::<Vec<_>>();
    if patterns.is_empty() {
        "<!>".to_string()
    } else {
        format!("[{}]", patterns.join("|"))
    }
}
