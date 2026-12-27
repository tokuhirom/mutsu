use super::*;

type DispatchShape = (Option<String>, bool, bool, bool, bool, bool, bool);
/// A candidate of a rule called by name: its pattern text, its `:sym<…>`, and
/// the package its code runs in (`None` for a built-in character class).
type TokenCallCandidate = (String, Option<String>, Option<Symbol>);

/// A routine resolution: the winning candidate, no candidate, or the
/// exception the dispatch itself raised (`X::Multi::Ambiguous`, a `where`
/// clause that died, a proto that refuses the arguments).
pub(crate) type Resolved = Result<Option<Arc<FunctionDef>>, RuntimeError>;

/// A method resolution: the winning candidate with the class that owns it, no
/// candidate, or the exception a candidate's `where` clause raised while the
/// candidates were matched.
pub(crate) type MethodResolved = Result<Option<(Symbol, MethodDef)>, RuntimeError>;

impl Interpreter {



    /// Whether `def` is a bind-check candidate: tied with another, the one
    /// declared first that binds wins instead of the call being ambiguous.
    pub(super) fn candidate_uses_order_sensitive_dispatch(&self, def: &FunctionDef) -> bool {
        self.types.params_use_order_sensitive_dispatch(dispatch_visible_params(def))
    }


    /// Whether two tied candidates' shapes differ only in declared types that are
    /// user-defined and incomparable (neither conforms to the other), such as a
    /// parent class and a role the argument's class composes. Rakudo orders
    /// candidates by the narrowness of their declared types alone, so such a pair
    /// is a tie and the call is ambiguous (#14846), not a win for the nearer one.
    // Cost: O(p * h), p = parameters, h = one `nominal_type_conforms` walk.
    pub(super) fn shapes_tie_on_incomparable_types(
        &self,
        a: &[DispatchShape],
        b: &[DispatchShape],
    ) -> bool {
        a.len() == b.len()
            && a.iter().zip(b).all(|(x, y)| {
                if x == y {
                    return true;
                }
                let (Some(tx), Some(ty)) = (&x.0, &y.0) else {
                    return false;
                };
                let user_defined = |t: &str| self.types.has_class(t) || self.types.has_role(t);
                x.1 == y.1
                    && x.2 == y.2
                    && x.3 == y.3
                    && x.4 == y.4
                    && x.5 == y.5
                    && x.6 == y.6
                    && user_defined(tx)
                    && user_defined(ty)
                    && !self.nominal_type_conforms(Symbol::intern(tx), Symbol::intern(ty))
                    && !self.nominal_type_conforms(Symbol::intern(ty), Symbol::intern(tx))
            })
    }

    /// The shape `def` dispatches a call with `positional_args` positional
    /// arguments by. An optional positional the call does not reach is left
    /// out: the ranking already compared it by its declared type
    /// (`RankProfile::unreached_wins`), so two candidates still tied here
    /// are tied on it too (`multi g(Int $a?)` / `multi g(Str $a?)` for `g()`
    /// is ambiguous, #12852).
    // Cost: O(p) plus one hierarchy walk per coercion type, p = parameters.
    pub(super) fn candidate_dispatch_shape(
        &self,
        def: &FunctionDef,
        args: &[Value],
        positional_args: usize,
    ) -> Vec<DispatchShape> {
        let mut positional = 0usize;
        let params = dispatch_visible_params(def);
        let bound = self.dispatch_param_arguments(&params, args);
        params
            .into_iter()
            .zip(bound)
            // A slurpy hash (`*%m`) never takes a positional, so it does not
            // change the candidate's dispatch shape: `multi f(*%m)` and
            // `multi f()` tie for `f()` and are reported ambiguous.
            .filter(|(p, _)| !(p.slurpy && p.name.starts_with('%')))
            .filter(|(p, _)| {
                if p.named || p.is_variadic() {
                    return true;
                }
                positional += 1;
                positional <= positional_args || !(p.optional_marker || p.default.is_some())
            })
            .map(|(p, arg)| {
                // Include sigil-based implicit type constraint in the shape
                // so that @-param and $-param are distinguishable.
                let effective_type = if let Some(tc) = p.type_constraint.as_deref() {
                    // A coercion param is shaped by the one of its two types
                    // that takes the argument, so that `Int() $` ties with
                    // `Int $` for 1 and with `Str() $` for "1" (both take it
                    // as an `Any`), and can be reported as ambiguous.
                    let shape = self
                        .parameter_dispatch_constraint(p, tc, arg.as_ref())
                        .to_string();
                    // Rakudo ignores the width within a native family when
                    // deciding whether equally-ranked candidates are
                    // ambiguous: `int`, `int8`, and `int32` all describe the
                    // same dispatch shape.
                    let shape = crate::runtime::native_types::native_family(
                        constraint_base_name(&shape),
                    )
                    .map(|family| format!("__native_{family}__"))
                    .unwrap_or(shape);
                    // A definiteness smiley (`:D`/`:U`/`:_`) is no dispatch
                    // distinction: rakudo ranks `multi f(Int $x)` and
                    // `multi f(Int:U $x)` (or `Int:D`) as tied, so a call
                    // both bind is ambiguous (#13064).
                    // A coercion type keeps it: `Str:D()` is narrower than
                    // `Str:D` for a Str.
                    let shape = match [":D", ":U", ":_"]
                        .iter()
                        .filter(|_| !crate::runtime::types::is_coercion_constraint(tc))
                        .find_map(|smiley| shape.strip_suffix(smiley))
                    {
                        Some(base) => base.to_string(),
                        None => shape,
                    };
                    Some(shape)
                } else if !p.is_variadic() && p.name.starts_with('@') {
                    Some("__sigil_@__".to_string())
                } else if !p.is_variadic() && p.name.starts_with('%') {
                    Some("__sigil_%__".to_string())
                } else if p.name.starts_with('&') {
                    Some("__sigil_&__".to_string())
                } else if !p.is_variadic() {
                    // An unconstrained `$`-param IS an `Any` param in raku, so
                    // `multi f(Any $x)` and `multi f($y)` are the same shape
                    // (and hence an ambiguous pair, not a silent win for
                    // whichever was declared first).
                    Some("Any".to_string())
                } else {
                    None
                };
                (
                    effective_type,
                    p.named,
                    p.sub_signature.is_some(),
                    p.literal_value.is_some(),
                    p.traits.iter().any(|t| t == "rw"),
                    // `is raw` is no dispatch distinction: rakudo ties
                    // `multi f($v is raw)` with `multi f($v)` and `f(Any:U)`,
                    // so `is default` can break the tie (PDF::COS `COERCE`).
                    false,
                    // Nor is `is copy`.
                    false,
                )
            })
            .collect()
    }

    /// `allow_builtin_char_class` gates whether a name with no user token
    /// definition may still resolve as a built-in regex character class
    /// (`alpha`, `digit`, `xdigit`, ...) — see
    /// [`Self::eval_token_call_candidates_at`].
    pub(crate) fn eval_token_call_values(
        &mut self,
        name: &str,
        arg_values: &[Value],
        allow_builtin_char_class: bool,
    ) -> Result<Option<String>, RuntimeError> {
        Ok(self
            .eval_token_call_values_at(name, arg_values, 0, allow_builtin_char_class)?
            .map(|(pattern, _)| pattern))
    }

    /// Like [`Self::eval_token_call_values`], but the LTM candidate filter measures each
    /// candidate's declarative prefix starting at character offset `start_pos`
    /// (for a `:pos(N)`/`:c(N)` subparse) rather than at the start of the subject.
    /// Returns the winning candidate's pattern together with its `:sym<...>`
    /// adverb (for a proto token candidate), so a `parse(:rule)` starting
    /// directly at a proto can dispatch the sym-specific action method.
    pub(super) fn eval_token_call_values_at(
        &mut self,
        name: &str,
        arg_values: &[Value],
        start_pos: usize,
        allow_builtin_char_class: bool,
    ) -> Result<Option<(String, Option<String>)>, RuntimeError> {
        Ok(self
            .eval_token_call_candidates_at(name, arg_values, start_pos, allow_builtin_char_class)?
            .and_then(|candidates| candidates.into_iter().next())
            .map(|(pattern, sym, _)| (pattern, sym)))
    }

    /// Like [`Self::eval_token_call_values_at`], but retains every candidate in
    /// LTM rank order. The ordinary dispatch callers need only the winner;
    /// `Grammar.parse(:rule<proto>)` must keep the rest available when that
    /// candidate fails its real match and the next one should be tried.
    ///
    /// `allow_builtin_char_class` must be `true` only for a genuine grammar
    /// start-rule / token-atom caller (`Grammar.subparse(:rule<xdigit>)`, a
    /// `<alpha>` regex atom): there, selecting a built-in character class with
    /// no user token of the same name is legitimate. An ordinary function-call
    /// fallback must pass `false` — a `multi sub alpha(Int $x)` whose dispatch
    /// just failed must raise `X::Multi::NoMatch`, not silently return the
    /// `<alpha>` built-in as a `Regex` (#9719).
    pub(super) fn eval_token_call_candidates_at(
        &mut self,
        name: &str,
        arg_values: &[Value],
        start_pos: usize,
        allow_builtin_char_class: bool,
    ) -> Result<Option<Vec<TokenCallCandidate>>, RuntimeError> {
        // Only a call by name (`A::x($cursor)`) reaches an `our token x` of `A`.
        let declared = if allow_builtin_char_class {
            self.resolve_token_defs(name)
        } else {
            self.code_variable_token_defs(name)
        };
        let defs = match declared {
            Some(defs) => defs,
            None => {
                // Rakudo allows a grammar's built-in regex character classes
                // to be selected as a start rule (`G.subparse('A', :rule<xdigit>)`).
                // They have no user token definition, but the ordinary regex
                // matcher already knows how to execute them.
                if allow_builtin_char_class
                    && super::regex::regex_helpers::is_builtin_character_class(name)
                {
                    return Ok(Some(vec![(format!("<{name}>"), None, None)]));
                }
                return Ok(None);
            }
        };
        // A lone candidate of a rule with no proto is called whatever its
        // measurement says (see the end of this function), so measuring it
        // would only copy the subject and run its NFA for nothing -- once per
        // level of a recursion through a wrapped token (#11404).
        let lone = defs.len() == 1 && !self.has_proto_token(name);
        let subject = match self.env.get("_").map(Value::view) {
            Some(ValueView::Str(s)) if !lone => Some(s.to_string()),
            _ => None,
        }
        .map(|s| {
            // Measure the candidate from the requested start position: a
            // `:pos(N)` subparse anchors there, so a candidate that only matches
            // later in the subject must still be considered.
            if start_pos == 0 {
                s
            } else {
                s.chars().skip(start_pos).collect::<String>()
            }
        });
        // Collect all matching candidates with their LTM rank key.
        // `ltm_rank_token_candidate_source` (ADR-0046 Decision 1) is the ONLY
        // trial here: it runs the candidate's LTM NFA (ADR-0125), which never
        // executes user code, so measuring a candidate cannot duplicate its
        // side effects (ADR-0009). It is the same primitive `|`-alternation
        // ranking uses (`ltm_branch_rank_key`), with ADR-0022's `litlen`
        // tie-break.
        // ((prefix_match_len, litlen), pattern, sym adverb of the candidate's def)
        let mut candidates: Vec<((usize, usize), TokenCallCandidate)> = Vec::new();
        let mut rejected: Vec<TokenCallCandidate> = Vec::new();
        // A `multi token` set is dispatched by signature: a candidate whose
        // parameters cannot bind the arguments (`multi token keyw {..}` beside
        // `multi token keyw($rx) {..}`, started with no arguments) is simply not
        // applicable. The error is only reported when no candidate applies.
        let multi = defs.len() > 1;
        let mut bind_error: Option<RuntimeError> = None;
        for def in defs {
            // `:sym<x>`, `:<x>` and bare `:x` candidates all name their variant, so
            // the start-rule action dispatch finds `method rule:x` for each.
            let sym = Self::extract_variant_ident(def.name.as_str());
            let evaluated = match self.eval_token_def(&def, arg_values) {
                Ok(evaluated) => evaluated,
                Err(err) if multi => {
                    bind_error.get_or_insert(err);
                    continue;
                }
                Err(err) => return Err(err),
            };
            if let Some(pattern) = evaluated {
                let package = Some(self.types.rule_code_package(&def));
                let candidate = |pattern| (pattern, sym, package);
                if let Some(ref text) = subject {
                    match self.ltm_rank_token_candidate_source(&pattern, text) {
                        (Some(rank), _) => candidates.push((rank, candidate(pattern))),
                        // Measurement stopped at a code atom, so it proves nothing
                        // about whether the candidate matches — keep it (ranked
                        // last) and let the real match decide.
                        (None, true) => candidates.push(((0, 0), candidate(pattern))),
                        // A fully declarative candidate that does not match at all.
                        (None, false) => rejected.push(candidate(pattern)),
                    }
                } else {
                    candidates.push(((0, 0), candidate(pattern)));
                }
            }
        }
        if candidates.is_empty()
            && rejected.is_empty()
            && let Some(err) = bind_error
        {
            return Err(err);
        }
        // Sort by (declarative prefix length, litlen), longest first. The sort
        // is stable, so an LTM tie falls back to declaration order (as in
        // Rakudo) — ADR-0022 §4.4's third and final tie-break.
        candidates.sort_by_key(|c| std::cmp::Reverse(c.0));
        if !candidates.is_empty() {
            return Ok(Some(
                candidates
                    .into_iter()
                    .map(|(_, candidate)| candidate)
                    .collect(),
            ));
        }
        // Nothing matched declaratively. With a single (non-proto) candidate
        // there is nothing to select between, and Rakudo runs no NFA for it:
        // it just calls the rule. The real match has observable effects even
        // when it fails — an action dispatched the moment a subrule reduces
        // during `Grammar.parse(:actions(...))`, a parse diagnostic cursor
        // (Grammar::PrettyErrors' `$*HIGHWATER`), a `~` goal that goes missing
        // and reaches `FAILGOAL` — so hand it back and let it run and fail.
        if rejected.len() == 1 && !self.has_proto_token(name) {
            return Ok(rejected.pop().map(|(p, _, package)| vec![(p, None, package)]));
        }
        if self.has_proto_token(name) {
            return Err(RuntimeError::new(format!(
                "No matching candidates for proto token: {}",
                name
            )));
        }
        Ok(None)
    }

    pub(super) fn eval_token_def(
        &mut self,
        def: &FunctionDef,
        arg_values: &[Value],
    ) -> Result<Option<String>, RuntimeError> {
        if def.empty_sig && !arg_values.is_empty() {
            return Err(Self::reject_args_for_empty_sig(arg_values));
        }
        // An argument-less literal rule renders the same way every time
        // (`token_render_memo`).
        let static_source = crate::runtime::token_render_memo::static_token_source(def, arg_values);
        if let Some(rendered) = static_source
            .as_deref()
            .and_then(crate::runtime::token_render_memo::rendered_token_pattern)
        {
            return Ok(Some(rendered));
        }
        self.refuse_extra_rule_positionals(def, arg_values)?;
        let saved_env = self.env.clone();
        // The rule's body is rendered in the scope it was declared in
        // (`regex_token_closure`), wherever the resolution runs from.
        self.install_token_def_capture(def);
        let saved_readonly = self.lexicals.enter_readonly_frame();
        let arg_values =
            &*crate::runtime::regex::regex_rule_nameds::accepted_args(&def.param_defs, arg_values);
        let rw_bindings = match self.bind_function_args_values_with_argspec(
            &def.param_defs,
            &def.params,
            arg_values,
            Some(crate::ast::body_reads_args_array(&def.body)),
            Some(
                def.param_defs.is_empty()
                    && !def.params.is_empty()
                    && arg_values.iter().any(|arg| {
                        matches!(
                            crate::runtime::types::unwrap_varref_value(arg.clone()).view(),
                            ValueView::Pair(..)
                        )
                    })
                    && crate::ast::body_reads_args_hash(&def.body),
            ),
        ) {
            Ok(bindings) => bindings,
            Err(e) => {
                self.env = saved_env;
                self.lexicals.exit_readonly_frame(saved_readonly);
                return Err(e);
            }
        };
        let invocation_id = self.async_state.take_invocation_id();
        let frame = RoutineFrame {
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
        self.record_profile_routine_frame(&frame);
        self.routine_stack.push(frame);
        let result = self.eval_decl_body_value(def);
        self.routine_stack.pop();
        // Subrule-call arguments are evaluated below, in the caller's scope; an
        // assignment in one (`<x($c++)>`) is logged in `pending_local_updates`
        // and must survive the env restore at the end of this frame.
        let pending_before = self.coherence.pending_local_updates.len();
        // Apply <sym> instantiation for proto token :sym<> variants
        let instantiate_sym = |pat: &str| -> String { Self::instantiate_token_pattern(def, pat) };
        // A slurpy `*@x` read by a `{ ... }` or `<?{ ... }>` block of
        // the body: the block runs in the caller's env at match time, where
        // the binding is gone, so its value is baked in as the subrule-call
        // path does (`resolve_one_token_pattern_with_args`). A wrapped token's
        // `callsame` renders it here (Regex::FuzzyToken's `*@words`). A slurpy
        // hash is in the call's window instead.
        let slurpy_names: Vec<String> = def
            .param_defs
            .iter()
            .filter(|pd| pd.slurpy && !pd.name.is_empty())
            .filter(|pd| !crate::runtime::regex::regex_rule_nameds::is_slurpy_hash(pd))
            .map(|pd| {
                pd.name
                    .trim_start_matches([':', '@', '%', '&', '!', '.', '*'])
                    .to_string()
            })
            .collect();
        let param_names: std::collections::HashSet<String> = def
            .params
            .iter()
            .map(|p| p.trim_start_matches(['$', '@', '%', '&', ':', '!', '.', '*']).to_string())
            .collect();
        let bare_names: Vec<String> = param_names.iter().cloned().collect();
        let thunks: Vec<(String, Value)> = if bare_names.is_empty() {
            Vec::new()
        } else {
            crate::runtime::regex::regex_qq_token_scope::body_qq_thunks(&def.body).collect()
        };
        let instantiate_sym = |this: &mut Self, pat: &str| -> String {
            let pat = instantiate_sym(pat);
            this.splice_param_qq_results(pat, &thunks, &bare_names)
        };
        let rendered = match result {
            Ok(v) => {
                if let ValueView::Regex(pat) = v.view() {
                    let pat = instantiate_sym(self, &pat);
                    let pat = self.bake_bound_params_into_regex_code_blocks(&pat, &slurpy_names);
                    Ok(Some(self.bake_bound_params_into_regex_arguments(
                        &self.interpolate_bound_regex_params(&pat, &param_names), &def.params,
                    )))
                } else if let ValueView::Str(s) = v.view() {
                    let s = instantiate_sym(self, &s);
                    let s = self.bake_bound_params_into_regex_code_blocks(&s, &slurpy_names);
                    Ok(Some(self.bake_bound_params_into_regex_arguments(
                        &self.interpolate_bound_regex_params(&s, &param_names), &def.params,
                    )))
                } else if v.is_nil() {
                    Ok(None)
                } else {
                    Ok(Some(v.to_string_value()))
                }
            }
            Err(e) if e.is_value_exit() => {
                let rv = e.return_value.unwrap();
                if let ValueView::Regex(pat) = rv.view() {
                    let pat = instantiate_sym(self, &pat);
                    let pat = self.bake_bound_params_into_regex_code_blocks(&pat, &slurpy_names);
                    Ok(Some(self.bake_bound_params_into_regex_arguments(
                        &self.interpolate_bound_regex_params(&pat, &param_names), &def.params,
                    )))
                } else if let ValueView::Str(s) = rv.view() {
                    let s = instantiate_sym(self, &s);
                    let s = self.bake_bound_params_into_regex_code_blocks(&s, &slurpy_names);
                    Ok(Some(self.bake_bound_params_into_regex_arguments(
                        &self.interpolate_bound_regex_params(&s, &param_names), &def.params,
                    )))
                } else if rv.is_nil() {
                    Ok(None)
                } else {
                    Ok(Some(rv.to_string_value()))
                }
            }
            Err(e) => Err(e),
        };
        let mut restored_env = saved_env;
        let arg_writes: Vec<(String, Value)> = self
            .coherence.pending_local_updates
            .get(pending_before.min(self.coherence.pending_local_updates.len())..)
            .unwrap_or_default()
            .iter()
            .filter(|(name, _)| {
                restored_env.contains_key(name)
                    && !def
                        .params
                        .iter()
                        .any(|p| p.trim_start_matches(['$', '@', '%', '&', ':']) == name)
            })
            .cloned()
            .collect();
        for (name, v) in arg_writes {
            restored_env.insert(name, v);
        }
        let mut rw_bindings = rw_bindings;
        self.drop_shared_aggregate_rw_bindings(&mut rw_bindings, &restored_env);
        self.apply_rw_bindings_to_env(&rw_bindings, &mut restored_env);
        self.merge_sigilless_alias_writes(&mut restored_env, &self.env);
        self.env = restored_env;
        self.lexicals.exit_readonly_frame(saved_readonly);
        if let (Some(source), Ok(Some(pattern))) = (static_source, &rendered) {
            crate::runtime::token_render_memo::remember_rendered_token_pattern(source, pattern);
        }
        rendered
    }
}

pub(crate) fn constraint_base_name(constraint: &str) -> &str {
    // A `::` here is a package separator (`Foo::Base`), not the start of
    // a smiley/adverb (`:D`, `:U`) — only a *lone* `:` ends the name.
    // Treating every `:` as a stop byte truncated every namespaced
    // constraint down to its first package segment (`Foo::Base` and
    // `Foo::Derived` both became `"Foo"`), which made two candidates
    // constrained by a namespaced base/derived pair compare as equally
    // (un)specific and let the base class win multi dispatch.
    let bytes = constraint.as_bytes();
    let mut end = constraint.len();
    let mut i = 0;
    while i < bytes.len() {
        match bytes[i] {
            b'[' | b'(' => {
                end = i;
                break;
            }
            b':' if bytes.get(i + 1) == Some(&b':') => i += 2,
            b':' => {
                end = i;
                break;
            }
            _ => i += 1,
        }
    }
    &constraint[..end]
}

pub(super) fn dispatch_visible_params(def: &FunctionDef) -> Vec<&ParamDef> {
    dispatch_visible_params_from(&def.param_defs)
}

/// Compute the parameters that participate in multi dispatch from a slice
/// of parameter definitions.
///
/// When a candidate's signature is a single capture parameter carrying a
/// subsignature (e.g. `multi sub foo(|c(Int $x))`), dispatch must rank and
/// tie-break on the subsignature's parameters, exactly as if they had been
/// written as a normal positional/named signature (`multi sub foo(Int $x)`).
/// Without flattening, every such candidate would look like a single
/// sigilless slurpy capture and all candidates would appear tied.
fn dispatch_visible_params_from(param_defs: &[ParamDef]) -> Vec<&ParamDef> {
    let visible: Vec<&ParamDef> = param_defs.iter().filter(|p| p.multi_invocant).collect();
    // Detect the "single capture with a subsignature" shape and descend
    // into the subsignature for dispatch purposes.
    if visible.len() == 1 {
        let p = visible[0];
        // A named capture `|c(...)` and an anonymous one `|(...)` are sigilless
        // slurpies carrying the real dispatch parameters in their
        // subsignature. `($a, $b)` is one positional parameter that takes its
        // argument apart, and ranks as that (#23279).
        let is_capture_subsig = p.slurpy && p.sigilless;
        if is_capture_subsig
            && p.type_constraint.is_none()
            && p.literal_value.is_none()
            && let Some(sub) = &p.sub_signature
        {
            return dispatch_visible_params_from(sub);
        }
    }
    visible
}

impl crate::runtime::type_state::TypeState {
    /// The per-parameter half of
    /// [`Interpreter::candidate_uses_order_sensitive_dispatch`], shared with
    /// method dispatch: a literal, a `where` clause, a subset type, or a
    /// destructuring sub-signature (`@ ($x)`, whatever it nests -- rakudo
    /// trial-binds it, #11027). A named parameter's rename parens
    /// (`:key($k)`) are not a destructure.
    // Cost: O(p), p = parameters; one registry lookup per typed parameter.
    pub(crate) fn params_use_order_sensitive_dispatch<'a>(
        &self,
        params: impl IntoIterator<Item = &'a ParamDef>,
    ) -> bool {
        params.into_iter().any(|p| {
            p.literal_value.is_some()
                || p.where_constraint.is_some()
                || (p.sub_signature.is_some()
                    && !crate::runtime::types::is_named_rename_sub_signature(p))
                || p.type_constraint
                    .as_deref()
                    .map(constraint_base_name)
                    .map(|base| self.registry().subsets.contains_key(base))
                    .unwrap_or(false)
        })
    }
}
