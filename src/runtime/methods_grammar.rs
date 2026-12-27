use super::*;
use crate::symbol::Symbol;
use crate::value::ValueView;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;
use super::regex::regex_grammar_cursor::{RuleEntry, RuleSelf, StartRule};

/// One live grammar-rule dynamic-variable frame. The marker is kept alive
/// until the caller has copied the final values into the rule's capture data.
pub(crate) struct GrammarDynvarFrame {
    saved: Vec<(String, Option<Value>)>,
    keys: Vec<String>,
    scope: super::regex::regex_helpers::GrammarDynvarScopeGuard,
}

/// Prefix of a grammar rule dynamic-variable declaration that sits inside a
/// group of the rule: the frame binds it uninitialised at entry and the
/// declaration atom runs the initializer when the group is reached (#16307).
pub(crate) const DEFERRED_DYNVAR_INIT: &str = "\u{1}";

impl Interpreter {
    /// The grammar class a parse receiver uses, including a runtime role
    /// composition on a type object or an instance.
    // Cost: O(r + c), r = composed roles, c = registered classes, plus role composition.
    pub(crate) fn grammar_receiver_class(
        &mut self,
        receiver: &Value,
    ) -> Result<Option<String>, RuntimeError> {
        let class_name = match receiver.view() {
            ValueView::Package(name) => name.resolve(),
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            ValueView::Mixin(inner, mixins) => match inner.as_ref().view() {
                ValueView::Package(_) => match self.types.mixin_class_of_type_object(receiver) {
                    Some(name) => name,
                    None => return Ok(None),
                },
                ValueView::Instance { class_name, .. } => {
                    let base = class_name.resolve();
                    if !self.class_is_grammar(&base) {
                        return Ok(None);
                    }
                    let roles = Self::mixin_role_applications(mixins);
                    if roles.is_empty()
                        || roles.iter().any(|(name, args)| {
                            args.is_some() || !self.types.registry().roles.contains_key(name)
                        })
                    {
                        return Ok(None);
                    }
                    let role_names: Vec<String> = roles.into_iter().map(|(name, _)| name).collect();
                    self.ensure_mixin_class(&base, &role_names)?
                }
                _ => return Ok(None),
            },
            _ => return Ok(None),
        };
        Ok(self.class_is_grammar(&class_name).then_some(class_name))
    }

    /// A rule/token body may declare a *dynamic* variable inline
    /// (`rule deal { :my %*PLAYED = (); … }`). Collect those declarations by
    /// rule so a real rule invocation can install them for its own dynamic
    /// extent. The old implementation evaluated the union of every rule's
    /// declarations here, before matching started; that made an unvisited rule
    /// visible to sibling actions and losing proto candidates (#8148).
    ///
    /// Returns the previous declaration table so nested/re-entrant parses can
    /// restore the enclosing grammar's table when they finish.
    fn establish_grammar_dynamic_vars(
        &mut self,
        package: &str,
    ) -> crate::runtime::regex_grammar_state::RuleDynvarDecls {
        let token_defs_gen =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        let cached = self
            .caches
            .grammar_dynvar_decls_cache
            .get(package)
            .filter(|(cached_gen, _)| *cached_gen == token_defs_gen)
            .map(|(_, decls)| decls.clone());
        let per_rule = match cached {
            Some(decls) => decls,
            None => {
                let computed = self.compute_grammar_rule_dynvar_decls(package);
                self.caches
                    .grammar_dynvar_decls_cache
                    .insert(package.to_string(), (token_defs_gen, computed.clone()));
                computed
            }
        };
        std::mem::replace(&mut self.regex_state.grammar_rule_dynvar_decls, per_rule)
    }


    /// Enter one grammar rule's dynamic-variable frame. Initializers are run
    /// only for a real match, never during LTM measurement or the diagnostic
    /// failure probe. The frame marker makes the corresponding `VarDecl` atom
    /// record the installed value without evaluating its initializer a second
    /// time.
    // Cost: O(d), d = the declarations entered, plus their initializers.
    pub(crate) fn enter_grammar_rule_dynvars(
        &mut self,
        rule_name: &str,
        sym: Option<&str>,
        entry: RuleEntry<'_>,
    ) -> Option<GrammarDynvarFrame> {
        if super::regex::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get)
            || super::regex::regex_helpers::CODE_ATOMS_INERT.with(std::cell::Cell::get)
        {
            return None;
        }
        // A start rule named with its candidate (`routine-declarator:sym<pattern>`,
        // the slang host's subparse, #16888) enters that candidate's own.
        let decls = self.grammar_rule_dynvar_decls_for(rule_name, sym)?;
        self.enter_grammar_dynvar_decls(&decls, entry)
    }

    /// Enter the proto candidate `name:sym<sym>`'s own declarations; the
    /// proto call entered the proto body's (#20742).
    // Cost: O(d), d = the declarations entered, plus their initializers.
    pub(crate) fn enter_grammar_candidate_dynvars(
        &mut self,
        name: &str,
        sym: Option<&str>,
        entry: RuleEntry<'_>,
    ) -> Option<GrammarDynvarFrame> {
        if super::regex::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get)
            || super::regex::regex_helpers::CODE_ATOMS_INERT.with(std::cell::Cell::get)
        {
            return None;
        }
        let decls = self.regex_state.grammar_candidate_dynvar_decls(name, sym)?;
        self.enter_grammar_dynvar_decls(&decls, entry)
    }

    /// Install one frame of declarations (see [`Self::enter_grammar_rule_dynvars`]).
    // Cost: O(d), d = the declarations, plus their initializers.
    pub(crate) fn enter_grammar_dynvar_decls(
        &mut self,
        decls: &[String],
        entry: RuleEntry<'_>,
    ) -> Option<GrammarDynvarFrame> {
        let needs_self = decls
            .iter()
            .any(|decl| super::regex::regex_code_atom::code_needs_self(decl));
        let self_mark =
            self.enter_rule_self(needs_self, entry.rule_self, entry.chars, entry.pkg);
        let mut keys = Vec::new();
        let mut saved = Vec::new();
        for decl in decls {
            let Some(raw_key) = dynamic_decl_var_key(decl) else {
                continue;
            };
            // A declaration nested in a group is bound uninitialised here (its
            // key is still owned by this frame, so what the group's atom
            // installs stays until the frame ends) and initialised by its
            // `VarDecl` atom when the group is reached.
            let deferred = decl.strip_prefix(DEFERRED_DYNVAR_INIT);
            let decl = deferred.map_or_else(|| decl.clone(), str::to_string);
            let decl = &decl;
            let env_keys = grammar_dynvar_env_keys(&raw_key);
            for key in &env_keys {
                if !saved.iter().any(|(saved_key, _)| saved_key == key) {
                    saved.push((key.clone(), self.env.get(key).cloned()));
                }
            }
            let main_key = env_keys[0].clone();
            if deferred.is_some() {
                keys.push(deferred_dynvar_scope_key(&main_key));
            }
            if !keys.contains(&main_key) {
                keys.push(main_key);
            }
            // A grammar rule owns this dynamic frame explicitly.  Evaluating a
            // `temp` declaration verbatim would let the ordinary VM temp scope
            // restore its value as soon as this initializer block returns,
            // before the rule body can see it.  Evaluate the same declaration as
            // a persistent `my` binding and let this frame's saved environment
            // restore it when the rule invocation ends.
            //
            // A bare `temp @*x` keeps the variable's current value (raku's
            // `temp` only restores on scope exit), so it is bound to a copy of
            // the value it shadows rather than to a fresh empty container.
            let bare_temp = decl
                .strip_prefix("temp ")
                .map(str::trim)
                .filter(|rest| !rest.contains('='));
            let copy = bare_temp.and_then(|name| {
                let (stmts, id) =
                    self.parse_regex_code_cached_with_id(&format!("{name}.clone;"))?;
                self.eval_block_value_cached(&stmts, id).ok()
            });
            if let (Some(copy), Some(name)) = (copy, bare_temp) {
                let key = grammar_dynvar_env_keys(name).remove(0);
                self.env.insert(key, copy);
                continue;
            }
            let eval_decl = decl
                .strip_prefix("temp ")
                .map(|rest| format!("my {rest}"))
                .unwrap_or_else(|| decl.clone());
            if let Some((stmts, id)) =
                self.parse_regex_code_cached_with_id(&format!("{eval_decl};"))
            {
                let _ = self.eval_block_value_cached(&stmts, id);
            }
        }
        if let Some(mark) = self_mark {
            self.end_scoped_fixtures(mark);
        }
        if keys.is_empty() {
            return None;
        }
        let scope = super::regex::regex_helpers::GrammarDynvarScopeGuard::enter(keys.clone());
        Some(GrammarDynvarFrame { saved, keys, scope })
    }


    /// Leave a grammar rule's frame and return the values held by its declared
    /// variables at the end of matching. Callers attach these values to the
    /// rule's capture node before restoring the caller's environment.
    pub(crate) fn exit_grammar_rule_dynvars(
        &mut self,
        frame: GrammarDynvarFrame,
    ) -> Vec<(String, Value)> {
        let GrammarDynvarFrame { saved, keys, scope } = frame;
        let values = keys
            .iter()
            .filter_map(|key| self.env.get(key).cloned().map(|value| (key.clone(), value)))
            .collect();
        drop(scope);
        for (key, prior) in saved.into_iter().rev() {
            match prior {
                Some(value) => {
                    self.env.insert(key, value);
                }
                None => {
                    self.env.remove(&key);
                }
            }
        }
        values
    }

    /// Snapshot a still-live rule frame into its top-level capture before the
    /// reduce walk starts. The start rule stays live through its action, so it
    /// cannot use the consuming `exit_grammar_rule_dynvars` helper yet.
    pub(crate) fn record_live_grammar_rule_dynvars(
        &self,
        frame: &GrammarDynvarFrame,
        caps: &mut RegexCaptures,
    ) {
        for key in &frame.keys {
            if !caps.regex_vars().contains_key(key)
                && let Some(value) = self.env.get(key).cloned()
            {
                caps.regex_vars_mut().insert(key.clone(), value);
            }
        }
    }

    /// A grammar body may declare a plain lexical (`grammar G { my @opts =
    /// <a b c>; token t:sym<x> { ... @opts ... } }`), unlike the `:my
    /// $*/%*/@*NAME` DYNAMIC declarations `establish_grammar_dynamic_vars`
    /// handles above. Such a body-level `my` is a lexical of the class/grammar
    /// body, not a global: its bare env binding is unbound once the body
    /// finishes, and the authoritative copy lives only in `package_lexicals`
    /// (see `news/2026-08/class-body-my-lexical-scope.md`). Method dispatch
    /// re-injects it fresh on every call via `inject_class_body_statics`; a
    /// grammar's token/rule bodies need the same treatment, because a
    /// non-static pattern (one that interpolates a `$`/`@`/`%` variable) is
    /// re-parsed against `self.env` on every match attempt rather than through
    /// normal method-call machinery — without this, `@opts` silently resolves
    /// to Nil during interpolation and vanishes from the compiled pattern
    /// instead of becoming its declared alternation.
    ///
    /// Walks the grammar's package and its MRO ancestors (mirroring
    /// `establish_grammar_dynamic_vars`) so an inherited grammar's own body
    /// statics are visible too. Returns the prior bindings so the caller can
    /// restore them when the parse ends.
    fn establish_grammar_body_statics(&mut self, package: &str) -> Vec<(String, Option<Value>)> {
        let mut packages = vec![package.to_string()];
        packages.extend(
            self.types.mro_readonly(package)
                .into_iter()
                .filter(|p| p != package),
        );
        let mut saved: Vec<(String, Option<Value>)> = Vec::new();
        for pkg in &packages {
            let entries: Vec<(String, Value)> = match self.lexicals.package_lexicals.read().get(pkg) {
                Some(statics) => statics
                    .iter()
                    .map(|(k, v)| (k.clone(), v.clone()))
                    .collect(),
                None => continue,
            };
            for (k, v) in entries {
                if saved.iter().any(|(sk, _)| sk == &k) {
                    continue;
                }
                saved.push((k.clone(), self.env.get(&k).cloned()));
                self.env.insert(k, v);
            }
        }
        saved
    }










    /// A `~` goal-matching conjunction whose opener matched but whose closer was
    /// never found records the goal (`record_goal_failure`). When the parse then
    /// fails overall, Raku hands that goal to the grammar's `FAILGOAL` method,
    /// which typically `die`s with a custom message; without one, the parse just
    /// reports the missing goal. Returns `None` when no goal failure is pending
    /// and `pattern` names no goal, leaving the ordinary failure path in charge.
    fn goal_failure_outcome(
        &mut self,
        package_name: &str,
        pattern: Option<&str>,
        text: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        let (goal, pos) = Self::take_pending_goal_failure().or_else(|| {
            let pattern = pattern?;
            let parsed = self.with_object_texts(|me| me.parse_regex(pattern))?;
            Some((first_goal_name(&parsed)?, text.chars().count()))
        })?;
        let goal = refine_goal_text_from_source(pattern, goal);
        // Rakudo calls `FAILGOAL` on the *cursor*, so the method's `self.pos`
        // reports where the goal went missing. Mint that cursor as an instance
        // of the grammar (which is how method resolution finds the grammar's own
        // `FAILGOAL`) carrying the Cursor positional state.
        if self
            .types.registry()
            .user_method_overloads(package_name, "FAILGOAL")
            .is_some()
        {
            let mut cursor_attrs = HashMap::new();
            cursor_attrs.insert("pos".to_string(), Value::int(pos as i64));
            cursor_attrs.insert("from".to_string(), Value::int(pos as i64));
            cursor_attrs.insert("to".to_string(), Value::int(pos as i64));
            cursor_attrs.insert("orig".to_string(), Value::str(text.to_string()));
            cursor_attrs.insert("target".to_string(), Value::str(text.to_string()));
            let cursor = Value::make_instance(Symbol::intern(package_name), cursor_attrs);
            if let Err(err) =
                self.call_method_with_values(cursor, "FAILGOAL", vec![Value::str(goal.clone())])
            {
                return Some(Err(err));
            }
        }
        self.env.assign_match_var(Value::NIL);
        Some(Ok(self.make_goal_failure_value(&goal, pos)))
    }

    fn make_goal_failure_value(&self, goal: &str, pos: usize) -> Value {
        let msg = format!("Cannot find {goal} near position {pos}");
        let mut ex_attrs = HashMap::new();
        ex_attrs.insert("message".to_string(), Value::str(msg));
        let exception = Value::make_instance(crate::sym!("X::AdHoc"), ex_attrs);

        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), exception);
        failure_attrs.insert("handled".to_string(), Value::TRUE);
        crate::value::failure_class::new_failure(failure_attrs)
    }

    pub(crate) fn dispatch_package_parse(
        &mut self,
        package_name: &str,
        method: GrammarParse,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.dispatch_package_parse_on(None, package_name, method, args)
    }

    /// [`Self::dispatch_package_parse`] for a parse called on `receiver`: an
    /// instance of the grammar is what the start rule's `self.new` is called
    /// on (a role's `method new` that only acts `if self.defined`, as
    /// Grammar::PrettyErrors', then runs), a type object or `None` builds from
    /// the type as before.
    pub(crate) fn dispatch_package_parse_on(
        &mut self,
        receiver: Option<&Value>,
        package_name: &str,
        method: GrammarParse,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.dispatch_package_parse_with_cp_position(receiver, package_name, method, args, None)
    }

    /// Internal cursor dispatch: `position` is already a code-point offset.
    // Cost: O(n), n = parsed text length, plus the grammar's rules.
    pub(crate) fn dispatch_package_parse_at_cp(
        &mut self,
        package_name: &str,
        method: GrammarParse,
        args: &[Value],
        position: usize,
        anchored: bool,
    ) -> Result<Value, RuntimeError> {
        self.dispatch_package_parse_with_cp_position(
            None,
            package_name,
            method,
            args,
            Some((position, anchored)),
        )
    }

    pub(super) fn dispatch_package_parse_with_cp_position(
        &mut self,
        receiver: Option<&Value>,
        package_name: &str,
        method: GrammarParse,
        args: &[Value],
        cp_position: Option<(usize, bool)>,
    ) -> Result<Value, RuntimeError> {
        // From 6.e on a parse leaves the caller's `$/` alone (#23500).
        let saved = self
            .grammar_parse_returns_failure(package_name)
            .then(|| self.save_match_state());
        let parsed =
            self.dispatch_package_parse_impl(receiver, package_name, method, args, cp_position);
        if let Some(saved) = saved {
            self.restore_match_state(saved);
        }
        // A parse that answered (a Match, or a failed Match) is over: a subrule
        // argument-binding error it recorded without raising belongs to that
        // parse alone and must not surface from the next unrelated `~~` or
        // `.parse` (YAMLish's failed `load-yaml`). An action's own `die` is the
        // exception: rakudo calls the action as the rule reduces, so the error
        // leaves `.parse` even though the match went on to succeed
        // (Config::TOML's duplicate-key checks).
        let action_error =
            crate::runtime::regex_parse::PENDING_ACTION_ERROR.with(|slot| slot.borrow_mut().take());
        if parsed.is_ok() {
            let _ = crate::runtime::regex_parse::PENDING_REGEX_ERROR
                .with(|slot| slot.borrow_mut().take());
            if let Some(error) = action_error {
                return Err(error);
            }
        }
        parsed
    }

    /// The text a grammar parses for `source`: an undefined value or an object
    /// is asked for its `.Str`, which warns or runs the class's own method.
    /// `.parse` then compares the end of the match with `.chars`, which only
    /// `Cool` types have: the second value is the one still to be asked.
    // Cost: O(1) for a `Str`; otherwise the value's `.Str`.
    fn defined_parse_subject(
        &mut self,
        source: Value,
        method: GrammarParse,
    ) -> Result<(Value, Option<Value>), RuntimeError> {
        let held = source.deref_container();
        let undefined = matches!(held.view(), ValueView::Package(_));
        if !undefined && !held.is_nil() && !matches!(held.view(), ValueView::Instance { .. }) {
            return Ok((source, None));
        }
        let text = if held.is_nil() {
            self.plain_hash_key(&held)?
        } else {
            self.render_str_value_checked(&held)?
        };
        let sized = !held.is_nil() && method.is_full() && !self.type_matches_value("Str", &held);
        Ok((Value::str(text), sized.then_some(held)))
    }

    fn dispatch_package_parse_impl(
        &mut self,
        receiver: Option<&Value>,
        package_name: &str,
        method: GrammarParse,
        args: &[Value],
        cp_position: Option<(usize, bool)>,
    ) -> Result<Value, RuntimeError> {
        // A previous parse may have returned a failed Match before consuming a
        // subrule binding error from the thread-local slot. Each parse starts
        // with its own error state, so that failure cannot poison the next one.
        let _ = crate::runtime::runtime_init::take_pending_regex_error();
        crate::runtime::regex_parse::PENDING_ACTION_ERROR.with(|slot| *slot.borrow_mut() = None);
        let mut source_arg: Option<Value> = None;
        let mut start_rule = "TOP".to_string();
        let mut rule_args: Vec<Value> = Vec::new();
        let mut actions_obj: Option<Value> = None;
        // `:pos(N)` anchors the (sub)parse to start exactly at position N;
        // `:c(N)`/`:continue(N)` starts searching from N. Both default to 0.
        let mut start_pos: Option<usize> = None;
        let mut continue_pos: Option<usize> = None;
        for arg in args {
            if let ValueView::Pair(key, value) = arg.view() {
                if key == "rule" || key == "token" {
                    start_rule = value.to_string_value();
                } else if key == "pos" {
                    // A variable's value arrives in its item container
                    // (`:$pos`, `pos => $p`).
                    start_pos = value
                        .deref_container()
                        .descalarize()
                        .as_int()
                        .and_then(|n| usize::try_from(n).ok());
                } else if key == "c" || key == "continue" {
                    continue_pos = value
                        .deref_container()
                        .descalarize()
                        .as_int()
                        .and_then(|n| usize::try_from(n).ok());
                } else if key == "args" {
                    // :args(\(42)) passes a Capture; :args(42,) / :args(:arg(42),)
                    // passes an Array. `rule_args` is a flat mixed vec that
                    // `bind_function_args_values` (below) classifies by Pair
                    // flavour, same as an ordinary call's argument vec — so
                    // flatten the Capture's two lanes back into that shape,
                    // and (ADR-0021) promote any Pair-shaped Array element to
                    // the named flavour: a `:args(...)` element is a rule
                    // argument regardless of the flavour a list literal
                    // mints by default (verified against raku: `:args(
                    // :arg(42),)` binds `rule(:$arg)`'s named param).
                    match value.view() {
                        ValueView::Capture { positional, named } => {
                            rule_args = positional.clone();
                            rule_args.extend(
                                named.iter().map(|(k, v)| Value::pair(k.clone(), v.clone())),
                            );
                        }
                        ValueView::Array(arr, _) => {
                            rule_args = arr
                                .iter()
                                .cloned()
                                .map(|item| match item.view() {
                                    ValueView::ValuePair(k, v) => match k.view() {
                                        ValueView::Str(s) => Value::pair(s.to_string(), v.clone()),
                                        _ => item,
                                    },
                                    _ => item,
                                })
                                .collect();
                        }
                        // A lone Pair (`:args(:validate)`, IP::Addr) is not
                        // a Capture or list: rakudo passes the start rule no
                        // arguments at all (verified: `TOP(Bool :$validate)`
                        // sees its default).
                        ValueView::Pair(..) | ValueView::ValuePair(..) => {
                            rule_args = Vec::new();
                        }
                        _ => {
                            rule_args = vec![value.clone()];
                        }
                    }
                } else if key == "actions" {
                    actions_obj = Some(value.deref_container());
                }
                continue;
            }
            if source_arg.is_none() {
                source_arg = Some(arg.clone());
            }
        }
        let Some(source_text) = source_arg else {
            return Err(RuntimeError::new(
                "Too few positionals passed; expected 2 arguments but got 1",
            ));
        };
        let (source_text, asked_for_chars) = if method.reads_file() {
            (source_text, None)
        } else {
            self.defined_parse_subject(source_text, method)?
        };
        // The subject as the payload the match runs on: a `Str` argument's own
        // payload, primed in the regex engine's subject cache, so parsing the
        // same string again (a slang host's every production in its unit) does
        // not copy it and collect its chars anew.
        let subject: std::sync::Arc<crate::value::StrBody> = if method.reads_file() {
            let path_buf = self.resolve_path(&source_text.to_string_value());
            match std::fs::read_to_string(&path_buf) {
                Ok(contents) => std::sync::Arc::new(crate::value::StrBody::Flat(contents)),
                Err(err) => return Err(native_io::fs_errors::read_whole_failed(&path_buf, &err)),
            }
        } else {
            crate::runtime::MatchTarget::primed_subject(&source_text)
        };
        let text: &str = subject.as_str();
        if let Some((position, anchored)) = cp_position {
            if anchored {
                start_pos = Some(position);
                continue_pos = None;
            } else {
                continue_pos = Some(position);
                start_pos = None;
            }
        } else {
            start_pos = start_pos.map(|pos| crate::value::match_helpers::grapheme_to_cp_index(text, pos));
            continue_pos = continue_pos.map(|pos| crate::value::match_helpers::grapheme_to_cp_index(text, pos));
        }

        // Every cursor this parse mints is of the grammar's type from the
        // start, not only once the parse finished (#12943).
        let _cursor_class_scope = crate::value::regex_caps::CursorClassScope::enter(
            text,
            Symbol::intern(package_name),
        );
        let saved_package = self.current_package();
        let saved_topic = self.env.get("_").cloned();
        let saved_made = self.env.get("made").cloned();
        self.env.remove("made");
        self.set_current_package(package_name.to_string());
        let has_start_rule = self.resolve_token_defs(&start_rule).is_some()
            || self.has_proto_token(&start_rule)
            || super::regex::regex_helpers::is_builtin_character_class(&start_rule);
        // A start rule with no `rule`/`token`/`regex`/proto definition may
        // still be an ordinary user-defined `method` -- a well-established
        // idiom for running setup code before delegating to a real rule
        // (issue #8752). Dispatch it via `dispatch_package_parse_via_method`
        // below instead of rejecting the whole parse outright.
        let is_method_start_rule =
            !has_start_rule && self.has_user_method(package_name, &start_rule);
        if !has_start_rule && !is_method_start_rule {
            self.set_current_package(saved_package);
            if let Some(old_topic) = saved_topic {
                self.env.insert("_".to_string(), old_topic);
            } else {
                self.env.remove("_");
            }
            // The missing thing is the *start rule* (`TOP` by default, or
            // whatever `:rule<...>` named), not the outer `.parse`/`.parsefile`
            // call -- raku reports it as a plain missing method on the grammar
            // (#9795).
            let user_methods = self.user_method_names_for_suggestions(package_name);
            return Err(crate::runtime::did_you_mean::method_not_found_with(
                &start_rule,
                package_name,
                &user_methods,
            ));
        }
        if let Some(source) = asked_for_chars
            && let Err(error) = self.call_method_with_values(source, "chars", Vec::new())
        {
            self.set_current_package(saved_package);
            return Err(error);
        }
        // A `.wrap` on the start rule itself (`G.^find_method('TOP').wrap(...)`)
        // must see the call `.parse` makes into it, just as a wrapped subrule
        // does (#9190). Run the wrapper here; its `callsame` re-enters this
        // function with the wrap check bypassed.
        let start_bypass = super::methods_grammar_wrapped_start::take_start_rule_wrap_bypass();
        if !is_method_start_rule
            && !start_bypass
            && let Some(chain) = self.token_method_wrap_chain(package_name, &start_rule)
        {
            self.set_current_package(saved_package);
            if let Some(made) = saved_made {
                self.env.insert("made".to_string(), made);
            }
            let pos = start_pos.or(continue_pos).unwrap_or(0);
            return self.call_wrapped_start_rule(
                package_name,
                &start_rule,
                (method, args, cp_position),
                crate::runtime::regex::regex_token_method::token_wrap_cursor(text, pos),
                &chain,
            );
        }
        // A custom HOW's `find_method` wrapper around the start rule, as for
        // every subrule (Grammar::Profiler::Simple counts `TOP` too).
        if !is_method_start_rule
            && !start_bypass
            && !self.types.registry().grammar_custom_how.is_empty()
        {
            let pos = start_pos.or(continue_pos).unwrap_or(0);
            // The wrapper's own call of the original rule (`$meth($cursor)`)
            // arrives here as a call of the start rule on the cursor: it is
            // the `.parse` the wrapper stands for.
            let result = if let Some(start_call) =
                super::methods_grammar_wrapped_start::take_custom_how_start(package_name)
            {
                Some(self.run_wrapped_start_rule_terminal(
                    &start_call.package,
                    start_call.method,
                    &start_call.args,
                    None,
                ))
            } else if method.is_full() {
                // TODO: `.subparse` is not wrapped: a rule called on a cursor
                // (a subrule reached through the custom HOW) enters here as an
                // internal `subparse` too, and cannot be told apart.
                self.call_custom_how_start_rule(package_name, &start_rule, (method, args), text, pos)
            } else {
                None
            };
            if let Some(result) = result {
                self.set_current_package(saved_package);
                if let Some(made) = saved_made {
                    self.env.insert("made".to_string(), made);
                }
                return result;
            }
        }
        self.env.insert("_".to_string(), Value::str_shared(subject.clone()));
        Self::clear_pending_goal_failure();
        let is_full_parse = method.is_full();
        // Expose the `:actions` object for the whole parse (candidate selection in
        // `eval_token_call_values` already runs the pattern, so the assertions can
        // fire before the main match) so that `<?{ ... }>` code assertions
        // referencing `$<x>.made` can run the relevant action method on a
        // just-matched named capture during parsing. raku runs actions
        // incrementally at reduce time; mutsu otherwise only runs them post-parse.
        // See `eval_regex_code_assertion`. Saved/restored so nested/re-entrant
        // parses stay balanced.
        let saved_grammar_actions = std::mem::replace(
            &mut self.regex_state.current_grammar_actions,
            actions_obj.clone(),
        );
        // Each subrule's action runs the moment it reduces and is never undone
        // by backtracking or by a failed parse, as in Rakudo (ADR-7576). The
        // start rule's own action, and any node the matcher did not file as a
        // subrule, is the post-parse walk's.
        let _reduce_dispatch_guard = actions_obj
            .is_some()
            .then(super::regex::regex_helpers::ReduceDispatchGuard::arm);
        // Establish any `:my $*/%*/@*… = …;` dynamic variables the grammar's rules
        // declare, so action methods run during the match share them (`%*PLAYED`).
        let saved_grammar_dynvars = self.establish_grammar_dynamic_vars(package_name);
        // Re-inject the grammar body's own `my` statics (`grammar G { my @opts
        // = ...; token t { ... } }`): a plain `my` (unlike the `:my $*...`
        // dynvars above) is unbound from `self.env` once the body finishes —
        // see `establish_grammar_body_statics`.
        let saved_grammar_body_statics = self.establish_grammar_body_statics(package_name);
        // A start rule may declare dynamically-scoped parameters
        // (`rule TOP ($*word, $*extra) { ... }`) that `.parse(:args(...))` fills
        // in. They must be in the dynamic scope before the rule's own pattern is
        // built, because that pattern may interpolate them — and they stay there
        // for the whole parse, so every subrule sees them.
        if !is_method_start_rule
            && let Some(completed) = self.named_rule_args_with_defaults(
                &start_rule,
                Symbol::intern(package_name),
                &rule_args,
                None,
            )
        {
            rule_args = completed;
        }
        let saved_start_rule_dynvars = self.install_subrule_dynamic_params_named(
            &start_rule,
            crate::symbol::Symbol::intern(package_name),
            &rule_args,
            None,
        );
        let candidate_from = start_pos.or(continue_pos).unwrap_or(0);
        // The start rule is an ordinary rule invocation too. Its frame must
        // remain live through reduction and its own action, then be restored
        // before the parse returns to the caller.
        let mut active_start_dynvars = None;
        let mut start_rule_params = None;
        if !is_method_start_rule {
            let def_file = self.rule_def_file_cached(
                Symbol::intern(package_name),
                Symbol::intern(&start_rule),
            );
            self.push_regex_routine(
                Symbol::intern(package_name),
                Symbol::intern(&start_rule),
                self.current_source_line(),
                self.executing_source_file_sym(),
                def_file,
            );
        }
        // The start rule runs on `self.new` (#10848): a built instance, so a
        // required attribute dies here as in rakudo. Only this parse's start
        // rule sees it; an enclosing parse's invocant is disarmed meanwhile.
        let outer_start = self.regex_state.arm_start_rule(None);
        let result = (|| -> Result<Value, RuntimeError> {
            let invocant = self.build_start_rule_invocant(
                receiver,
                Symbol::intern(package_name),
                text,
                candidate_from,
            )?;
            if !is_method_start_rule {
                self.regex_state.arm_start_rule(Some(StartRule {
                    invocant: invocant.clone(),
                    name: Symbol::intern(&start_rule),
                    code_package: Symbol::intern(package_name),
                }));
            }
            if is_method_start_rule {
                return self.dispatch_package_parse_via_method(
                    super::methods_grammar_method_start::MethodStartRuleCall {
                        invocant: &invocant,
                        package_name,
                        start_rule: &start_rule,
                        text,
                        is_full_parse,
                        start_pos,
                        continue_pos,
                        rule_args: &rule_args,
                    },
                    &mut actions_obj,
                );
            }
            let candidates = match self.eval_token_call_candidates_at(
                &start_rule,
                &rule_args,
                candidate_from,
                true,
            ) {
                Ok(Some(candidates)) => candidates,
                Ok(None) => {
                    // Check for pending regex error (e.g., <sym> used outside proto regex)
                    if let Some(err) = crate::runtime::runtime_init::take_pending_regex_or_action_error() {
                        return Err(err);
                    }
                    // No candidate reaches the main match below; a `~`
                    // goal the start rule names must still reach
                    // `FAILGOAL`.
                    let start_source = self
                        .resolve_token_defs(&start_rule)
                        .and_then(|defs| defs.into_iter().next())
                        .and_then(|def| Self::token_pattern_from_def(&def));
                    if let Some(outcome) =
                        self.goal_failure_outcome(package_name, start_source.as_deref(), text)
                    {
                        return outcome;
                    }
                    self.env.assign_match_var(Value::NIL);
                    if is_full_parse {
                        return Ok(self.parse_failure_for_pattern(package_name, text, start_source.as_deref()));
                    }
                    return Ok(self.make_failed_match_value(
                        text,
                        start_pos.unwrap_or(0),
                        package_name,
                        actions_obj.as_ref(),
                    ));
                }
                Err(err)
                    if err
                        .message
                        .contains("No matching candidates for proto token") =>
                {
                    self.env.assign_match_var(Value::NIL);
                    if is_full_parse {
                        return Ok(self.parse_failure_for_pattern(package_name, text, None));
                    }
                    return Ok(self.make_failed_match_value(
                        text,
                        start_pos.unwrap_or(0),
                        package_name,
                        actions_obj.as_ref(),
                    ));
                }
                Err(err) => return Err(err),
            };
            let failure_pattern = candidates.first().map(|(pattern, ..)| pattern.clone());

            // The code of the rule's pattern reads its parameters from the
            // env. One without an argument has its default there.
            let readonly_frame = self.lexicals.enter_readonly_frame();
            start_rule_params = Some((
                readonly_frame,
                self.bind_start_rule_params(&start_rule, &rule_args),
            ));

            // When `.parse` fails because the start rule matched only a PREFIX,
            // that prefix's match tree is still what Rakudo dispatched actions
            // over at reduce time, so keep it instead of throwing it away.
            let mut partial_match: Option<RegexCaptures> = None;
            let mut matched: Option<(RegexCaptures, Option<String>)> = None;
            for (pattern, sym, code_package) in candidates {
                if let Some(package) = code_package {
                    self.regex_state.set_start_rule_package(package);
                }
                let candidate_dynvars = self.enter_grammar_rule_dynvars(
                    &start_rule,
                    sym.as_deref(),
                    RuleEntry {
                        rule_self: RuleSelf::Start(invocant.clone()),
                        chars: &[],
                        pkg: Symbol::intern(package_name),
                    },
                );
                let mut candidate_partial = None;
                let captures = if method.is_full()
                    && start_pos.is_none()
                {
                    self.regex_match_with_captures_full_from_start_tracking_partial(
                        &pattern,
                        text,
                        &mut candidate_partial,
                    )
                } else if let Some(pos) = start_pos {
                    // `:pos(N)` — (sub)parse anchored to begin exactly at N; a
                    // `.parse` must still reach the end (checked below).
                    self.regex_match_with_captures_at(&pattern, text, pos)
                } else if let Some(cpos) = continue_pos {
                    // `:c(N)`/`:continue(N)` — search for a match from N onwards.
                    self.regex_match_with_captures_from(&pattern, text, cpos)
                } else {
                    // A plain `.subparse` begins at 0 (the check below refuses any
                    // other start): anchored, so a failed start rule does not
                    // retry at every later position, running its code blocks there
                    // (raku runs them once) and costing a scan of the text.
                    let _anchor = super::regex::regex_helpers::SubparseAnchor::arm();
                    self.regex_match_with_captures(&pattern, text)
                };
                // Check for pending regex error (e.g., <sym> used outside proto regex)
                if let Some(err) = crate::runtime::runtime_init::take_pending_regex_or_action_error() {
                    return Err(err);
                }
                let had_partial = candidate_partial.is_some();
                if partial_match.is_none() {
                    partial_match = candidate_partial;
                }
                // A full parse stops at the first candidate that matched a
                // prefix. The start rule itself succeeded, so the overall
                // parse must report the leftover input rather than backtrack
                // into a lower-ranked proto candidate. Only a candidate that
                // failed to match at all may fall through to the next one.
                if is_full_parse && had_partial {
                    active_start_dynvars = candidate_dynvars;
                    break;
                }
                if let Some(captures) = captures {
                    active_start_dynvars = candidate_dynvars;
                    matched = Some((captures, sym));
                    break;
                }
                if let Some(frame) = candidate_dynvars {
                    let _ = self.exit_grammar_rule_dynvars(frame);
                }
            }
            let Some((mut captures, start_rule_sym)) = matched else {
                // Embedded `{ … }` blocks already ran inline as the cursor
                // reached them, so their side effects persist even though the
                // OVERALL parse failed (`regex TOP { x { $x = 42 } }` against
                // 'xxx') — raku runs them regardless of the final verdict, and
                // nothing has to be replayed here to reproduce that.
                //
                // The parse failed, but subrules reduced along the way — raku
                // already ran their actions. Dispatch the longest partial tree
                // (which includes the start rule's own action) when there is one.
                let partial_end = partial_match.as_ref().map_or(0, |caps| caps.to);
                if let Some(ref mut actions) = actions_obj
                    && let Some(mut caps) = partial_match.take()
                {
                    if let Some(frame) = active_start_dynvars.as_ref() {
                        self.record_live_grammar_rule_dynvars(frame, &mut caps);
                    }
                    let pt = caps.target_or_new(text);
                    self.reduce_regex_captures_made_for_rule(&mut caps, Some(&pt), Some(&start_rule));
                    self.dispatch_partial_parse_actions(&caps, actions, &start_rule, text)?;
                }
                if let Some(outcome) =
                    self.goal_failure_outcome(package_name, failure_pattern.as_deref(), text)
                {
                    return outcome;
                }
                self.env.assign_match_var(Value::NIL);
                if is_full_parse {
                    return Ok(self.parse_failure_for_pattern_from(
                        package_name,
                        text,
                        failure_pattern.as_deref(),
                        partial_end,
                    ));
                }
                // A failed `.subparse` yields a failed Match, not a Failure.
                return Ok(self.make_failed_match_value(
                        text,
                        start_pos.unwrap_or(0),
                        package_name,
                        actions_obj.as_ref(),
                    ));
            };
            let gtarget = captures.target_or_new(text);
            // raku: a `Grammar` IS a `Match` subclass, so every cursor a parse
            // mints — the top-level result and every nested capture, including
            // ones matched by a token inherited from a parent grammar — reports
            // the *invoked* grammar's own type, not `Match`. The class is a
            // per-parse-run property, which is exactly what the shared
            // `MatchTarget` already is: stamping it here retags the whole
            // cursor tree at once (`set_cursor_class` writes a shared cell), so
            // no class has to be threaded through the regex engine.
            gtarget.set_cursor_class(crate::symbol::Symbol::intern(package_name));
            if let Some(frame) = active_start_dynvars.as_ref() {
                self.record_live_grammar_rule_dynvars(frame, &mut captures);
            }
            self.reduce_regex_captures_made_for_rule(
                &mut captures,
                Some(&gtarget),
                Some(&start_rule),
            );
            // A subparse must begin at the requested offset (0, or `:pos(N)`);
            // `:c(N)` allows any start >= N, so it is exempt from the check.
            let required_from = start_pos.or(if continue_pos.is_some() {
                None
            } else {
                Some(0)
            });
            if let Some(want) = required_from
                && captures.cursor_from() != want
            {
                self.env.assign_match_var(Value::NIL);
                if is_full_parse {
                    return Ok(self.parse_failure_for_pattern(package_name, text, failure_pattern.as_deref()));
                }
                return Ok(self.make_failed_match_value(
                        text,
                        start_pos.unwrap_or(0),
                        package_name,
                        actions_obj.as_ref(),
                    ));
            }
            // The CURSOR must reach the end: a `)>` marker narrows `.to` but
            // not how far the parse got.
            if method.is_full()
                && captures.cursor_pos() != text.chars().count()
            {
                // The start rule matched a PREFIX of the text, so `.parse` fails —
                // but raku ran every action along the way, including the start
                // rule's own. Dispatch the partial tree, then replay the reduces
                // that fell outside it (the trailing attempt that made the parse
                // stop short is exactly one of those).
                if let Some(ref mut actions) = actions_obj {
                    self.dispatch_partial_parse_actions(&captures, actions, &start_rule, text)?;
                }
                self.env.assign_match_var(Value::NIL);
                return Ok(self.make_parse_failure_value(text, captures.cursor_pos()));
            }
            for (i, v) in captures.positional.iter().enumerate() {
                self.env
                    .insert(i.to_string(), Value::str(captures.slot_text(v)));
            }
            // A `.subparse(:rule)` made by an instance call (`self.rule`, `self."$name"`)
            // leaves its captures for a regex atom that called the user method
            // delegating to it (#17179).
            if !method.is_full() && actions_obj.is_none() {
                super::regex::regex_token_method::stash_delegate_caps(
                    &start_rule,
                    package_name,
                    captures.from,
                    captures.to,
                    captures.clone(),
                );
            }
            let extras = crate::value::ParseResultExtras {
                made: self.env.get_sym(crate::symbol::wk::made()).cloned(),
                actions: actions_obj.clone(),
                // A parse that started directly at a proto token (`:rule` naming
                // a proto) matched via one `:sym<...>` candidate; record it so
                // action dispatch can call the sym-specific method.
                sym: start_rule_sym.as_deref().map(Symbol::intern),
                capture_alias_map: captures.take_capture_alias_map(),
                pos: captures.narrowed_pos(),
            };
            let cursor = captures.take_cursor();
            let cap = Value::match_cap_node_full(
                captures.from as i64,
                captures.to as i64,
                &captures.positional,
                &captures.named,
                captures.regex_vars(),
                cursor,
            );
            let match_obj = Value::make_parse_result_match(cap, gtarget, extras);
            // Reset stale numeric/named capture vars from any previous match.
            self.reset_capture_env_vars();
            // Set named capture env vars from the match's own capture node,
            // which leaves the result unmaterialized (#18207).
            let named = match match_obj.match_lazy_named_values() {
                Some(named) => named,
                None => match match_obj.match_named().as_ref().map(Value::view) {
                    Some(ValueView::Hash(named_hash)) => named_hash
                        .iter()
                        .map(|(k, v)| (Symbol::intern(k), v.clone()))
                        .collect(),
                    _ => Vec::new(),
                },
            };
            for (k, v) in named {
                let key = super::methods_grammar_action_env::angle_key_sym(k);
                self.env.insert_sym(key, v);
            }
            self.env.assign_match_var(match_obj.clone());

            // Invoke action methods if :actions was provided
            let match_obj = if let Some(ref mut actions) = actions_obj {
                // Action methods run with `self` bound to the actions object.
                // Restore the caller's `self` afterwards so a nested sub in the
                // caller (which resolves `self` from env via `GetSelfOrNoSelf`)
                // doesn't see the actions object leaked in. (Same hazard the
                // stringify path fixes for `try_compiled_method_or_interpret`.)
                // The Match already carries the actions object (`updates`
                // above), and an action mutates that same object in place.
                self.invoke_grammar_actions(match_obj, actions, &start_rule)?
            } else {
                match_obj
            };

            self.env.assign_match_var(match_obj.clone());
            Ok(match_obj)
        })();
        self.regex_state.arm_start_rule(outer_start);

        if !is_method_start_rule {
            self.routine_stack.pop();
        }

        if let Some(frame) = active_start_dynvars.take() {
            let _ = self.exit_grammar_rule_dynvars(frame);
        }

        if let Some((readonly_frame, saved)) = start_rule_params {
            self.lexicals.exit_readonly_frame(readonly_frame);
            self.restore_subrule_dynamic_params(saved.unwrap_or_default());
        }
        // Tear down the start rule's dynamically-scoped parameters.
        if let Some(saved) = saved_start_rule_dynvars {
            self.restore_subrule_dynamic_params(saved);
        }
        // Restore the enclosing parse's declaration table. Rule frames own the
        // actual environment bindings, so there is no parse-wide dynamic env
        // restore here anymore.
        self.regex_state.grammar_rule_dynvar_decls = saved_grammar_dynvars;
        // Restore whatever `establish_grammar_body_statics` overwrote.
        for (key, prev) in saved_grammar_body_statics {
            match prev {
                Some(v) => {
                    self.env.insert(key, v);
                }
                None => {
                    self.env.remove(&key);
                }
            }
        }
        self.set_current_package(saved_package);
        if let Some(old_topic) = saved_topic {
            self.env.insert("_".to_string(), old_topic);
        } else {
            self.env.remove("_");
        }
        if let Some(old_made) = saved_made {
            self.env.insert("made".to_string(), old_made);
        } else {
            self.env.remove("made");
        }
        self.regex_state.current_grammar_actions = saved_grammar_actions;
        // In Raku 6.c/6.d, Grammar.parse/parsefile returns Nil on failure.
        // In 6.e+, it returns a Failure object. The decision is keyed on the
        // grammar's *declaration* revision (captured as type metadata), not the
        // globally-current language version: the latter is a mutable thread-local
        // that gets reset to the default whenever the parser re-enters (e.g. while
        // compiling a regex during the parse), so reading it here is unreliable.
        let grammar_is_6e = self.grammar_parse_returns_failure(package_name);
        if is_full_parse
            && !grammar_is_6e
            && let Ok(v) = &result
            // A successful parse is a lazy Match: test the tag, not its
            // `view()`, which would materialize every capture (#12917).
            && !v.is_lazy_match_value()
            && let ValueView::Instance { class_name, .. } = v.view()
            && crate::value::failure_class::is_failure_class(class_name)
        {
            return Ok(Value::NIL);
        }
        result
    }


    /// Run the actions over the match tree of a parse that FAILED because the
    /// start rule covered only part of the input: Rakudo dispatched every one of
    /// them at reduce time, including the start rule's own. Anything that reduced
    /// outside that tree (the trailing attempt that made the parse stop short) is
    /// replayed afterwards.
    fn dispatch_partial_parse_actions(
        &mut self,
        caps: &RegexCaptures,
        actions: &mut Value,
        start_rule: &str,
        text: &str,
    ) -> Result<(), RuntimeError> {
        let partial = match_object_from_captures(caps, text);
        self.invoke_grammar_actions(partial, actions, start_rule)?;
        Ok(())
    }

    /// Whether a failed full `.parse` of `package_name` hands its `Failure`
    /// back (6.e and later) rather than `Nil` (6.c/6.d). The decision is keyed
    /// on the grammar's *declaration* revision (captured as type metadata),
    /// not the globally-current language version: the latter is a mutable
    /// thread-local that gets reset to the default whenever the parser
    /// re-enters (e.g. while compiling a regex during the parse), so reading
    /// it mid-parse is unreliable.
    // Cost: O(1).
    pub(super) fn grammar_parse_returns_failure(&self, package_name: &str) -> bool {
        match self
            .types
            .type_metadata
            .get(package_name)
            .and_then(|meta| meta.get("language-revision"))
            .map(Value::view)
        {
            Some(ValueView::Str(rev)) => rev.as_str() >= "e",
            _ => crate::parser::current_language_version().starts_with("6.e"),
        }
    }

    pub(super) fn parse_failure_for_pattern(
        &mut self,
        package_name: &str,
        text: &str,
        pattern: Option<&str>,
    ) -> Value {
        self.parse_failure_for_pattern_from(package_name, text, pattern, 0)
    }

    /// [`Self::parse_failure_for_pattern`] when the live match already reached
    /// `known_end` (the end of the start rule's longest partial match). The
    /// probe cannot see past a grammar method it is not allowed to call, so the
    /// live answer is its floor.
    fn parse_failure_for_pattern_from(
        &mut self,
        package_name: &str,
        text: &str,
        pattern: Option<&str>,
        known_end: usize,
    ) -> Value {
        if let Some(goal) = pattern.and_then(extract_tilde_goal_from_source) {
            return self.make_goal_failure_value(&goal, text.chars().count());
        }
        // A 6.c/6.d grammar's failed `.parse` returns `Nil`: the Failure built
        // here is dropped unseen, so the diagnostic probe (a second full
        // match of the start rule) would be wasted (#22602).
        if !self.grammar_parse_returns_failure(package_name) {
            return self.make_parse_failure_value(text, known_end);
        }
        let best_end = pattern
            .map(|pat| self.longest_complete_prefix_end(pat, text))
            .unwrap_or(0)
            .max(known_end);
        self.make_parse_failure_value(text, best_end)
    }

    /// How far a failed `.parse` got, for the failure message: the longest prefix of
    /// the input that the pattern matches in full.
    ///
    /// This is a diagnostic, so it must not execute the grammar's code atoms —
    /// otherwise a `<?{ … }>` runs purely to build an error message (ADR-0009).
    /// `CODE_ATOMS_INERT` makes both kinds of code atom zero-width no-ops, so the
    /// probe measures the pattern's declarative skeleton.
    ///
    /// "The pattern matches `text[0..end]` in full" is the same statement as "the
    /// pattern has a complete match starting at 0 that ends at `end`", once the
    /// trailing `$` is dropped: on a *truncated* string `$` is satisfied exactly
    /// when the match ends at the truncation point, which is what enumerating the
    /// ends already gives. So one all-ends walk answers for every prefix at once,
    /// replacing a per-prefix re-match loop that was O(input length) *full matches*
    /// on the failure path — and whose common case (no prefix matches, so the loop
    /// runs to the end) was its worst case.
    ///
    /// The equality assumes the pattern's success at a given end depends only on the
    /// characters it consumed. A look-ahead near the boundary can see text the
    /// truncated string would not have, so it may now succeed where the old loop
    /// failed; the answer is a diagnostic position either way.
    pub(super) fn longest_complete_prefix_end(&mut self, pattern: &str, text: &str) -> usize {
        let saved = super::regex::regex_helpers::CODE_ATOMS_INERT.replace(true);
        // The probe skips the code blocks that assign a rule's `:my` variables,
        // so a subrule argument naming one binds `Nil` and records a binding
        // error (YAMLish's `<value=map($new-indent)>`). Rakudo has no such
        // second walk: the error belongs to the probe alone, and the slot
        // holds only what the real parse recorded.
        let pending = super::regex_parse::PENDING_REGEX_ERROR.with(|e| e.borrow_mut().take());
        let best = self.all_complete_match_ends_max(pattern, text);
        super::regex_parse::PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = pending);
        super::regex::regex_helpers::CODE_ATOMS_INERT.set(saved);
        best
    }

    fn all_complete_match_ends_max(&mut self, pattern: &str, text: &str) -> usize {
        let Some(parsed) = self.with_object_texts(|me| me.parse_regex(pattern)) else {
            return 0;
        };
        // A different pattern from `parsed`: its derived analyses (the compiled
        // program among them, which bakes in the `$` anchor) are its own.
        let mut syntax = parsed.syntax.clone();
        syntax.anchor_end = false;
        let probe = RegexPattern::from_syntax(syntax);
        let chars: Vec<char> = text.chars().collect();
        let pkg = self.current_package_sym();
        self.regex_match_ends_from_caps_in_pkg(&probe, &chars, 0, pkg)
            .into_iter()
            .map(|(end, _)| end)
            .max()
            .unwrap_or(0)
    }

    /// A failed `.subparse` yields a *failed* `Match` (gists as `#<failed match>`,
    /// `.Bool` is `False` but `.defined` is `True`), NOT the `Failure` that a
    /// full `.parse` returns. The `__failed_match__` marker drives both the gist
    /// (see `match_gist`) and truthiness. Like a successful cursor it is an
    /// instance of the invoked grammar (rakudo: `G.subparse("x").WHAT` is
    /// `(G)`, so it passes a `--> G:D` return check) and keeps the parse's
    /// `:actions` object.
    pub(super) fn make_failed_match_value(
        &self,
        text: &str,
        from: usize,
        grammar: &str,
        actions: Option<&Value>,
    ) -> Value {
        let mut failed = crate::runtime::regex::regex_cursor::make_cursor_value(grammar, text, from as i64, -1, true);
        if let Some(actions) = actions
            && let ValueView::Instance { attributes, .. } = failed.view()
        {
            let mut attrs = attributes.as_map().clone();
            attrs.insert("actions".to_string(), actions.clone());
            failed = Value::make_instance(Symbol::intern(grammar), attrs);
        }
        failed
    }

    pub(super) fn make_parse_failure_value(&self, text: &str, best_end: usize) -> Value {
        let chars: Vec<char> = text.chars().collect();
        let pos = best_end.saturating_sub(1).min(chars.len());
        let line_start = chars[..pos]
            .iter()
            .rposition(|ch| *ch == '\n')
            .map(|idx| idx + 1)
            .unwrap_or(0);
        let line_end = chars[pos..]
            .iter()
            .position(|ch| *ch == '\n')
            .map(|offset| pos + offset)
            .unwrap_or(chars.len());
        let pre: String = chars[line_start..pos].iter().collect();
        let post = if pos >= chars.len() || chars[pos] == '\n' {
            "<EOL>".to_string()
        } else {
            chars[pos..line_end].iter().collect()
        };
        let line = chars[..pos].iter().filter(|ch| **ch == '\n').count() as i64 + 1;

        let mut ex_attrs = HashMap::new();
        ex_attrs.insert("reason".to_string(), Value::str_from("unknown"));
        ex_attrs.insert("filename".to_string(), Value::str_from("<anon>"));
        ex_attrs.insert("pos".to_string(), Value::int(pos as i64));
        ex_attrs.insert("line".to_string(), Value::int(line));
        ex_attrs.insert("pre".to_string(), Value::str(pre));
        ex_attrs.insert("post".to_string(), Value::str(post));
        ex_attrs.insert("highexpect".to_string(), Value::array(Vec::new()));
        let exception = Value::make_instance(crate::sym!("X::Syntax::Confused"), ex_attrs);

        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), exception);
        // TODO: Grammar.parse/subparse should return a failed Match, not a Failure.
        // Mark as handled so that stringifying doesn't throw prematurely.
        failure_attrs.insert("handled".to_string(), Value::TRUE);
        crate::value::failure_class::new_failure(failure_attrs)
    }
}

/// The environment keys occupied by one grammar dynamic variable. Scalar
/// dynamics have both the sigil-less matcher key (`*x`) and the sigiled
/// compatibility alias (`$*x`); array/hash dynamics have only their full
/// sigiled key.
pub(crate) fn grammar_dynvar_env_keys(raw_key: &str) -> Vec<String> {
    let key = if raw_key.starts_with('$') && raw_key[1..].starts_with('*') {
        raw_key[1..].to_string()
    } else {
        raw_key.to_string()
    };
    let mut keys = vec![key.clone()];
    if key.starts_with('*') {
        keys.push(format!("${key}"));
    }
    keys
}

/// Take a rule frame apart for an owner that installs and removes it more
/// than once (the compiled regex engine's call window, `rx_scope`): what
/// the frame's bindings shadowed, and its declared keys. The frame's scope
/// marker ends here; the owner marks the keys itself while the frame is
/// installed (`grammar_dynvar_scope_push`).
// Cost: O(1).
pub(crate) fn into_window_parts(
    frame: GrammarDynvarFrame,
) -> (Vec<(String, Option<Value>)>, Vec<String>) {
    let GrammarDynvarFrame { saved, keys, scope } = frame;
    drop(scope);
    (saved, keys)
}

/// How many `[ … ]` / `( … )` groups of `pattern` are open at byte offset
/// `at`. Quoted strings, `\x` escapes, `{ … }` code blocks and `< … >`
/// assertions (which hold character classes of their own) are skipped whole.
// Cost: O(at), at = the offset.
fn pattern_group_depth_at(pattern: &str, at: usize) -> usize {
    let bytes = pattern.as_bytes();
    let mut depth = 0usize;
    let mut i = 0usize;
    while i < at {
        match bytes[i] {
            b'\\' => i += 1,
            quote @ (b'\'' | b'"') => {
                i += 1;
                while i < at && bytes[i] != quote {
                    if bytes[i] == b'\\' {
                        i += 1;
                    }
                    i += 1;
                }
            }
            open @ (b'{' | b'<') => {
                let close = if open == b'{' { b'}' } else { b'>' };
                let mut nested = 1usize;
                i += 1;
                while i < at && nested > 0 {
                    match bytes[i] {
                        b'\\' => i += 1,
                        c if c == open => nested += 1,
                        c if c == close => nested -= 1,
                        _ => {}
                    }
                    i += 1;
                }
                continue;
            }
            b'[' | b'(' => depth += 1,
            b']' | b')' => depth = depth.saturating_sub(1),
            _ => {}
        }
        i += 1;
    }
    depth
}

/// What a rule's frame lists beside the key `key` of a variable whose
/// initializer waits for its group ([`DEFERRED_DYNVAR_INIT`]).
// Cost: O(n), n = the length of `key`.
fn deferred_dynvar_scope_key(key: &str) -> String {
    format!("{DEFERRED_DYNVAR_INIT}{key}")
}

/// Whether the innermost live rule frame that declares the dynamic variable
/// `name` does so inside a group, so that its `VarDecl` atom owns the
/// initializer (see [`DEFERRED_DYNVAR_INIT`]).
// Cost: O(f) hash probes, f = the live rule frames.
pub(crate) fn grammar_dynvar_is_deferred(name: &str) -> bool {
    let key = grammar_dynvar_env_keys(name).remove(0);
    let deferred = deferred_dynvar_scope_key(&key);
    super::regex::regex_helpers::grammar_dynvar_scope_also(&key, &deferred)
}

/// The declaration `decl` as a rule's entry binds it when a group of the rule
/// holds it: without its initializer ([`DEFERRED_DYNVAR_INIT`]).
// Cost: O(n), n = the length of `decl`.
pub(crate) fn deferred_dynvar_decl(decl: &str) -> String {
    let bare = decl.split_once('=').map_or(decl, |(name, _)| name);
    format!("{DEFERRED_DYNVAR_INIT}{}", bare.trim())
}

/// Collect `:my $*/%*/@*… = …;` declaration substrings (main-slang code
/// between `:my ` and the terminating `;`) from a rule pattern.
///
/// Walks the `:` positions rather than every character: the declaration can
/// only start at one, and testing a position used to mean materializing the
/// whole remaining pattern as an owned `String`, which made the scan
/// quadratic in the pattern length (1.3% of a YAMLish parse, and 2.6% of the
/// allocations in it, for an answer that is almost always "no declarations").
pub(super) fn collect_dynamic_var_decls(pattern: &str, out: &mut Vec<String>) {
    let mut rest = pattern;
    while let Some(colon) = rest.find(':') {
        let at = &rest[colon..];
        // `:` is one byte, so the tail is on a char boundary.
        rest = &at[1..];
        let Some(after) = at
            .strip_prefix(':')
            .filter(|decl| {
                matches!(
                    mutsu_syntax::regex_source_scan::regex_declarator(decl),
                    Some("my" | "our" | "temp")
                )
            })
            .map(|decl| decl.trim_start_matches(char::is_alphabetic))
        else {
            continue;
        };
        // Only dynamic (`*`-twigil) declarations concern us.
        let trimmed = after.trim_start();
        let mut sigil_and_twigil = trimmed.chars();
        if matches!(sigil_and_twigil.next(), Some('$' | '@' | '%'))
            && sigil_and_twigil.next() == Some('*')
        {
            // Collect `my … ` up to the `;`.
            let decl = &at[1..];
            let decl = decl.split(';').next().unwrap_or(decl);
            // A declaration inside a group (`[ ';' :my $*x = 1; <b> ]?`)
            // is visible from the rule's entry (as the uninitialised `Any`,
            // so the rules it calls and the rule's own code find it) but
            // its initializer runs when the group is reached, not at entry:
            // running it up front set the variable even when the group
            // never matched (#16307). Such a declaration is recorded bare,
            // behind `DEFERRED_DYNVAR_INIT`.
            if pattern_group_depth_at(pattern, pattern.len() - at.len()) == 0 {
                out.push(decl.trim().to_string());
            } else {
                out.push(deferred_dynvar_decl(decl));
            }
        }
    }
}

/// The env key (`%*PLAYED` → `%*PLAYED`) declared by a `my`/`temp`
/// `$*/%*/@*NAME …`
/// declaration string, or `None` if it is not a simple dynamic declaration.
pub(crate) fn dynamic_decl_var_key(decl: &str) -> Option<String> {
    let decl = decl.strip_prefix(DEFERRED_DYNVAR_INIT).unwrap_or(decl);
    let declarator = mutsu_syntax::regex_source_scan::regex_declarator(decl)
        .filter(|declarator| matches!(*declarator, "my" | "our" | "temp"))?;
    let rest = decl[declarator.len()..].trim_start();
    let mut chars = rest.chars();
    let sigil = chars.next()?;
    if !matches!(sigil, '$' | '@' | '%') || chars.next()? != '*' {
        return None;
    }
    let name: String = rest
        .chars()
        .skip(2)
        .take_while(|c| c.is_alphanumeric() || *c == '_' || *c == '-')
        .collect();
    if name.is_empty() {
        return None;
    }
    Some(format!("{sigil}*{name}"))
}

fn first_goal_name(pattern: &RegexPattern) -> Option<String> {
    for token in &pattern.tokens {
        match &token.atom {
            RegexAtom::GoalMatch { goal_text, .. } => return Some(goal_text.clone()),
            RegexAtom::Group(inner) | RegexAtom::CaptureGroup(inner) => {
                if let Some(goal) = first_goal_name(inner) {
                    return Some(goal);
                }
            }
            RegexAtom::Alternation(alts) | RegexAtom::SequentialAlternation(alts) => {
                for alt in alts {
                    if let Some(goal) = first_goal_name(alt) {
                        return Some(goal);
                    }
                }
            }
            _ => {}
        }
    }
    None
}

fn extract_tilde_goal_from_source(pattern: &str) -> Option<String> {
    tilde_goal_texts_from_source(pattern)
        .into_iter()
        .next()
}

/// Advance past a run of pattern *separators* — literal whitespace and the
/// explicit `<.ws>` / `<ws>` atoms a `rule`'s sigspace compiles source
/// whitespace into. Reports whether any `<.ws>`-style atom was among them.
fn skip_regex_separators(chars: &[char], mut i: usize) -> (usize, bool) {
    const WS_FORMS: [&str; 4] = ["<.ws>", "<ws>", "<.ws?>", "<ws?>"];
    let mut had_ws_rule = false;
    loop {
        while i < chars.len() && chars[i].is_whitespace() {
            i += 1;
        }
        let rest: String = chars[i..chars.len().min(i + 8)].iter().collect();
        match WS_FORMS
            .iter()
            .find(|form| rest.starts_with(**form))
            .map(|form| form.chars().count())
        {
            Some(len) => {
                i += len;
                had_ws_rule = true;
            }
            None => return (i, had_ws_rule),
        }
    }
}

/// Every goal a `~` conjunction names in `pattern`, as its *source* text —
/// which is what Rakudo hands to `FAILGOAL`. The goal keeps the whitespace
/// that separates it from the conjunction's content, so `'[' ~ ']' \w+`
/// reports `"']' "` (hence the doubled space in the canonical
/// `Cannot find ']'  near position 4`). The matcher's own record is only the
/// atom's reconstructed text (`']'`), which cannot carry that spacing.
fn tilde_goal_texts_from_source(pattern: &str) -> Vec<String> {
    let chars: Vec<char> = pattern.chars().collect();
    let mut out = Vec::new();
    let mut i = 0usize;
    while i < chars.len() {
        match chars[i] {
            '\\' => {
                i += 2;
                continue;
            }
            '~' => {}
            _ => {
                i += 1;
                continue;
            }
        }
        i += 1;
        // `rule`'s sigspace has already turned the source whitespace around
        // the goal into explicit `<.ws>` atoms, so skip those too.
        i = skip_regex_separators(&chars, i).0;
        if i >= chars.len() {
            break;
        }
        let start = i;
        match chars[i] {
            quote @ ('\'' | '"') => {
                i += 1;
                while i < chars.len() && chars[i] != quote {
                    if chars[i] == '\\' {
                        i += 1;
                    }
                    i += 1;
                }
                i = (i + 1).min(chars.len());
            }
            '<' => {
                let mut depth = 0usize;
                while i < chars.len() {
                    match chars[i] {
                        '<' => depth += 1,
                        '>' => {
                            depth -= 1;
                            if depth == 0 {
                                i += 1;
                                break;
                            }
                        }
                        _ => {}
                    }
                    i += 1;
                }
            }
            _ => {
                // A bare goal atom (`~ ] ...`, `~ \) ...`) runs to the next
                // whitespace.
                while i < chars.len() && !chars[i].is_whitespace() {
                    if chars[i] == '\\' {
                        i += 1;
                    }
                    i += 1;
                }
                i = i.min(chars.len());
            }
        }
        let atom_end = i;
        let (next, had_ws_rule) = skip_regex_separators(&chars, i);
        i = next;
        let atom: String = chars[start..atom_end].iter().collect();
        let mut goal = deparse_goal_atom(&atom);
        if had_ws_rule {
            // The separator was compiled away into `<.ws>`; the source it
            // stands for was a single run of whitespace.
            goal.push(' ');
        } else {
            goal.extend(&chars[atom_end..i]);
        }
        out.push(goal);
    }
    out
}

/// Refine a matcher-recorded goal (`']'`) to the source form Rakudo reports
/// (`"']' "`) when `pattern` names the same goal. Falls back to the recorded
/// text — a goal that failed inside some *other* rule's pattern is not
/// findable in the start rule's source.
fn refine_goal_text_from_source(pattern: Option<&str>, recorded: String) -> String {
    let recorded = deparse_goal_atom(&recorded);
    let Some(pattern) = pattern else {
        return recorded;
    };
    let candidates = tilde_goal_texts_from_source(pattern);
    if let Some(found) = candidates
        .iter()
        .find(|candidate| candidate.trim_end() == recorded)
    {
        return found.clone();
    }
    // The matcher only records a single-character or `<name>` goal as text;
    // a longer literal (`'ab'`) arrives as the placeholder `goal`. With one
    // `~` in the pattern the source names it unambiguously.
    if recorded == "goal"
        && let [only] = candidates.as_slice()
        && !only.starts_with(['[', '<', '\\'])
    {
        return only.clone();
    }
    recorded
}

/// A quoted literal goal as rakudo's RakuAST deparse spells it: bare when
/// it is all word characters (`'ab'` is `ab`), otherwise double-quoted with
/// `\` and `"` escaped (`']'` is `"]"`). Anything that is not a quoted
/// literal (`<b>`, `[ ... ]`, `\)`) is kept as written.
// Cost: O(n), n = the atom's length.
fn deparse_goal_atom(atom: &str) -> String {
    let mut chars = atom.chars();
    let (Some(open), Some(close)) = (chars.next(), atom.chars().next_back()) else {
        return atom.to_string();
    };
    if atom.chars().count() < 2 || open != close || !matches!(open, '\'' | '"') {
        return atom.to_string();
    }
    let inner: Vec<char> = atom.chars().skip(1).take(atom.chars().count() - 2).collect();
    let mut content = String::new();
    let mut it = inner.iter().copied();
    while let Some(c) = it.next() {
        if c == '\\'
            && let Some(next) = it.next()
        {
            if next == open || next == '\\' {
                content.push(next);
            } else {
                content.push(c);
                content.push(next);
            }
        } else {
            content.push(c);
        }
    }
    if !content.is_empty() && content.chars().all(|c| c.is_alphanumeric() || c == '_') {
        return content;
    }
    let mut out = String::from("\"");
    for c in content.chars() {
        if c == '\\' || c == '"' {
            out.push('\\');
        }
        out.push(c);
    }
    out.push('"');
    out
}

/// Build the Match object a capture node describes, with `orig` set to the
/// whole parse text so `.orig`/`.prematch` work on it.
fn match_object_from_captures(caps: &RegexCaptures, text: &str) -> Value {
    Value::make_match_object_full_with_regex_vars(
        caps.from as i64,
        caps.to as i64,
        &caps.positional,
        &caps.named,
        caps.regex_vars(),
        caps.rare().and_then(|rare| rare.cursor.clone()),
        caps.target_or_new(text),
    )
}
