//! `Routine::Dispatcher.add_dispatchee`: adding candidates to a `proto` after
//! its declaration (ecosystem `JSON::Fast::Hyper`, `CLI::Version`,
//! `shorten-sub-commands`).
use crate::value::{FunctionDefHostExt};
use super::*;
use crate::symbol::Symbol;
use crate::value::ValueView;

impl Interpreter {
    /// Whether one of a dispatcher's captured `candidates` has a `.wrap`
    /// chain on its declaration's cell (`&name.candidates[0].wrap`, #21058).
    // Cost: O(c), c = candidates; O(1) when nothing was wrapped.
    pub(crate) fn captured_candidate_wrapped(candidates: &[Value]) -> bool {
        crate::value::RoutineCell::any_wrapped()
            && candidates.iter().any(|cand| {
                matches!(cand.view(), ValueView::Sub(cand) if cand.routine_cell.has_wrappers())
            })
    }

    /// The candidates a dispatcher code value dispatches over: the family it
    /// captured (`__mutsu_multi_dispatch_candidates`) plus those
    /// `add_dispatchee` added to it since. `None` when `data` is not such a
    /// dispatcher.
    // Cost: O(c), c = candidates.
    pub(crate) fn captured_dispatch_candidates(
        data: &crate::value::SubData,
    ) -> Option<Vec<Value>> {
        let (captured, _) = data
            .env
            .get_sym(crate::symbol::well_known::multi_dispatch_candidates())
            .cloned()
            .and_then(Value::into_array)?;
        let mut candidates: Vec<Value> = captured.iter().cloned().collect();
        candidates.extend(data.routine_cell.added_dispatchees());
        Some(candidates)
    }


    /// `&proto.add_dispatchee(&code)`: make `other` a candidate of the proto
    /// `package::name`.
    ///
    /// A code VALUE (`ValueView::Sub` — an anonymous `sub (...) { }`, a
    /// closure, or a named routine's `&name`) is held by the proto as that
    /// value (#10929): its registry row carries the value in
    /// [`FunctionDef::dispatchee`], selection ranks the row by its signature
    /// like any declared candidate, and running it calls the value, so the
    /// candidate keeps the lexicals it closed over. A materialized multi
    /// dispatcher contributes each of its captured candidates. A bare
    /// `Routine` handle (no code value behind it) still copies the routine's
    /// registry rows.
    // Cost: O(r + c * a), r = registry size (scan for a `Routine` handle's rows), c = candidates
    // of `other`, a = parameters per candidate.
    pub(super) fn add_routine_dispatchee(
        &mut self,
        package: &str,
        name: &str,
        other: &Value,
    ) -> Result<(), RuntimeError> {
        let proto_key = crate::qualified::qualified(Symbol::intern(package), Symbol::intern(name));
        let proto_key = proto_key.as_str();
        let other = match other.view() {
            ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Sub(_)) => {
                inner.as_ref()
            }
            _ => other,
        };
        match other.view() {
            ValueView::Sub(data) => {
                let candidates = data
                    .env
                    .get_sym(crate::symbol::well_known::multi_dispatch_candidates())
                    .cloned()
                    .and_then(Value::into_array);
                match candidates {
                    Some((candidates, _)) => {
                        for candidate in candidates.iter() {
                            if matches!(candidate.view(), ValueView::Sub(_)) {
                                self.add_value_dispatchee(proto_key, name, candidate);
                            }
                        }
                    }
                    None => self.add_value_dispatchee(proto_key, name, other),
                }
                Ok(())
            }
            ValueView::Routine {
                name: oname,
                package: opkg,
                ..
            } => self.add_registered_dispatchee(proto_key, opkg, oname),
            _ => Err(RuntimeError::new(
                "add_dispatchee requires a Routine argument",
            )),
        }
    }

    /// Register the code value `code` as a candidate row of `proto_key`.
    // Cost: O(a + b), a = parameters of `code`, b = its body (one fingerprint hash).
    fn add_value_dispatchee(&mut self, proto_key: &str, proto_name: &str, code: &Value) {
        let Some(mut def) = dispatchee_function_def(code, proto_name) else {
            return;
        };
        // The row extends the family from the unit that adds it. Left unset it
        // would read as the main program's, which a module's private family
        // hides from its own `sub EXPORT` and shows to every importer without
        // the family's other candidates.
        def.source_file = self.executing_source_file_for_module_load();
        let key = dispatchee_row_key(proto_key, &def);
        self.with_block_routine_view(|this| this.insert_multi_overload(&key, def));
    }

    /// Copy every registry row of the routine `opkg::oname` into `proto_key`.
    // Cost: O(r + c * a), r = registry size, c = rows of the routine, a = parameters per row.
    fn add_registered_dispatchee(
        &mut self,
        proto_key: &str,
        opkg: Symbol,
        oname: Symbol,
    ) -> Result<(), RuntimeError> {
        let single = crate::qualified::qualified(opkg, oname);
        let single = single.as_str();
        let multi_prefix = format!("{single}/");
        let defs: Vec<_> = self
            .types.routines()
            .functions
            .iter_all()
            .filter(|(k, _)| {
                let k = k.resolve();
                k == single || k.starts_with(&multi_prefix)
            })
            .map(|(_, d)| d.clone())
            .collect();
        if defs.is_empty() {
            return Err(RuntimeError::new(format!(
                "Cannot add dispatchee: no routine named '{oname}' found"
            )));
        }
        self.with_block_routine_view(|this| {
            for def in defs {
                let key = dispatchee_row_key(proto_key, &def);
                this.insert_multi_overload(&key, (*def).clone());
            }
        });
        Ok(())
    }



    /// The narrowest of a multi dispatcher's captured `candidates` for `args`,
    /// for a dispatcher whose family no name reaches from the caller (a
    /// lexical `proto`'s `&name` returned out of its module, #12474).
    ///
    /// The candidates become [`FunctionDef::dispatchee`] rows and go through
    /// the by-name resolver's own ranking, so narrowness, `where` tie-breaks
    /// and `X::Multi::Ambiguous` follow the same rules as a by-name call
    /// rather than declaration order. `Ok(None)` when none applies.
    ///
    /// With the winner comes its deferral chain: the other captured
    /// candidates, narrowest first, which `callsame` / `nextsame` walk,
    /// testing each against the arguments only when they reach it (a block's
    /// `multi` called through its binding after the block exited, ADR-12529
    /// phase 2).
    // Cost: O(c * a + c log c), c = captured candidates, a = parameters per candidate.
    pub(super) fn pick_captured_multi_candidate(
        &mut self,
        family: &str,
        candidates: &[Value],
        args: &[Value],
    ) -> Result<Option<(Value, super::MultiRemaining, bool)>, RuntimeError> {
        // A keyable call is answered from a plan cached per candidate set and
        // argument types (`captured_multi_plan_winner`); the walk below is the
        // miss tail for calls that cannot be keyed.
        if let Some(answer) = self.captured_multi_plan_winner(family, candidates, args) {
            return Ok(Self::captured_pick_of(answer?));
        }
        // One declared `multi` can be captured more than once (it sits under
        // several registry keys), each copy a distinct Sub value: keep the
        // first copy of each declaration, as the by-name gather's dedup does.
        let mut seen = std::collections::HashSet::new();
        let rows: Vec<(String, std::sync::Arc<FunctionDef>)> = candidates
            .iter()
            .filter(|code| match code.view() {
                ValueView::Sub(data) => seen.insert(captured_declaration_key(&data)),
                _ => false,
            })
            .filter_map(|code| {
                let mut def = dispatchee_function_def(code, family)?;
                // Its `where` clauses and defaults run in its declaring unit.
                if let ValueView::Sub(data) = code.view() {
                    def.source_file = data.source_file.map(|file| file.resolve());
                }
                Some((family.to_string(), std::sync::Arc::new(def)))
            })
            .collect();
        let mut ordered = rows.clone();
        let Some(winner) = self.choose_best_in_scope_candidate(family, args, rows, None, &CallSite::none())? else {
            return Ok(None);
        };
        let Some(code) = winner.dispatchee().cloned() else {
            return Ok(None);
        };
        self.sort_deferral_chain(&mut ordered);
        // The chain is filtered lazily, as the by-name dispatch's is: the
        // `callsame`/`nextsame` walk tests each candidate against the
        // (possibly new) arguments when it reaches it. Testing them here
        // would run a losing candidate's `where` on every call (#13183).
        let remaining = ordered.into_iter().map(|(_, cand)| cand).collect();
        Ok(Some((
            code,
            super::MultiRemaining::from_vec(remaining, Some(winner.body_fingerprint())),
            false,
        )))
    }

    /// A captured plan's winner as [`Self::pick_captured_multi_candidate`]
    /// answers it.
    // Cost: O(1).
    pub(super) fn captured_pick_of(
        winner: Option<super::multi_dispatch_plan::CapturedWinner>,
    ) -> Option<(Value, super::MultiRemaining, bool)> {
        let (winner, remaining, key_decided) = winner?;
        let code = winner.dispatchee()?.clone();
        let fingerprint = Some(winner.body_fingerprint());
        Some((
            code,
            super::MultiRemaining::from_vec(remaining, fingerprint),
            key_decided,
        ))
    }

    /// Run `candidate`, the winner [`Self::pick_captured_multi_candidate`]
    /// chose from a dispatcher value's captured `family` candidates, as a
    /// dispatch: inside a multi-dispatch frame over `remaining` (so
    /// `callsame`/`nextsame` defer to the next captured candidate) and a
    /// samewith context that re-dispatches through `dispatcher` itself, since
    /// no name reaches the family from here.
    // Cost: O(1) around the call.
    pub(super) fn call_captured_multi_winner(
        &mut self,
        family: &str,
        candidate: Value,
        remaining: super::MultiRemaining,
        args: Vec<Value>,
        dispatcher: Value,
        key_decided: bool,
    ) -> Result<Value, RuntimeError> {
        // #13183: the winner's `where` clauses and subset predicates already
        // ran against these exact arguments to make it the winner, so its
        // bind may trust that verdict, as a by-name dispatch does (#8697).
        // Armed only for an unwrapped candidate (a wrapper would bind first
        // and consume the flag for its own signature), and only after the
        // arguments are reified, so no user code runs between arming the
        // flag and the candidate's bind taking it.
        let (rw_params, constraint_verified_id) = match candidate.view() {
            ValueView::Sub(data) => (
                super::builtins_dispatch_next::rw_scalar_positional_params(&data.param_defs),
                (!self.has_wrap_chain(&data)
                    && data
                        .param_defs
                        .iter()
                        .any(|pd| self.types.param_runs_constraint_predicate(pd)))
                .then_some(data.id),
            ),
            _ => (Vec::new(), None),
        };
        // A winner a keyed stage program picked had every nominal parameter
        // check answered by the argument-type key: its bind need not repeat
        // them (`nominal_verified_candidate`). Only for the plain shape the
        // program's per-argument verdict covers -- one positional parameter
        // per argument, no named or slurpy parameter, no pair argument -- and
        // an unwrapped candidate (a wrapper would bind first).
        let nominal_verified_id = match candidate.view() {
            ValueView::Sub(data)
                if key_decided
                    && data.param_defs.len() == args.len()
                    && data.param_defs.iter().all(|pd| {
                        !pd.named && !pd.slurpy && !pd.double_slurpy && !pd.is_variadic()
                    })
                    && !args.iter().any(|a| a.unwrap_varref().is_any_pair_value())
                    && !self.has_wrap_chain(&data) =>
            {
                Some(data.id)
            }
            _ => None,
        };
        if constraint_verified_id.is_some() || nominal_verified_id.is_some() {
            self.reify_map_grep_seq_args(&args)?;
        }
        let dispatch_token = self.dispatch.next_dispatch_token();
        self.dispatch.multi_dispatch_stack.push((
            family.to_string(),
            remaining,
            args.clone(),
            rw_params,
            dispatch_token,
        ));
        self.dispatch.push_samewith_callable_context(dispatcher.clone());
        self.dispatch.constraint_verified_candidate = constraint_verified_id;
        self.dispatch.nominal_verified_candidate = nominal_verified_id;
        // A module routine's own `my` statics are its whole scope for those
        // names: a same-named lexical of the calling frame (a class static its
        // method injected) must not answer for them. The named-call entry
        // injects the declaring package's statics the same way.
        let mut shadowed_by_statics: Vec<(crate::symbol::Symbol, Option<Value>)> = Vec::new();
        if let ValueView::Sub(data) = candidate.view()
            && !crate::qualified::is_global_package(data.package)
        {
            let package = data.package.resolve();
            if self.lexicals.class_has_package_lexicals(&package) {
                self.inject_class_body_statics_saving(&package, &mut shadowed_by_statics);
            }
        }
        // The general call runs the candidate with the family's dispatcher
        // bound as `&<family>`; the light bind never reads the candidate's env,
        // so it takes the candidate as it is.
        let result = match self.call_captured_winner_light(&candidate, &args, &dispatcher, key_decided) {
            Some(result) => result,
            None => {
                let family_name = (!family.is_empty()).then_some(family);
                let candidate = self.caches.bind_family_dispatcher(&candidate, family_name, &dispatcher);
                self.call_sub_value(candidate, args)
            }
        };
        self.restore_class_body_statics(shadowed_by_statics.into_iter());
        // Not consumed (the call took a path with no general bind): never let
        // it reach an unrelated later bind.
        self.dispatch.constraint_verified_candidate = None;
        self.dispatch.nominal_verified_candidate = None;
        self.dispatch.pop_samewith_context();
        self.dispatch.multi_dispatch_stack.pop();
        result
    }

    /// Run a captured family's winner through the verified positional light
    /// bind (ADR-18580 D2, #18267 stage 4), or `None` to leave the call to
    /// the general closure call. Only a winner a keyed stage program picked
    /// (`key_decided`), which is a routine's own compiled body
    /// (`compiled_routine`, the candidates `sub_value_from_multi_candidates`
    /// builds), unwrapped, with positional arguments its light bind admits.
    /// The body runs as the by-name dispatch of the same candidate runs it;
    /// the dispatch frame and samewith context are the caller's.
    // Cost: O(p) admission, p = parameters, plus the call.
    fn call_captured_winner_light(
        &mut self,
        candidate: &Value,
        args: &[Value],
        dispatcher: &Value,
        key_decided: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if !key_decided {
            return None;
        }
        let ValueView::Sub(data) = candidate.view() else {
            return None;
        };
        let cf = data.compiled_routine.clone()?;
        // Only an operator family: its body reaches the family through the
        // operator's lexical import chain, never by a name the candidate's
        // own env binds (an escaped `&b` calling `b(...)`), and only a body
        // that reads no variable of its declaring scope by name, which the
        // general call's captured env would answer and the light bind's
        // caller env might not.
        // A plain family (#22860) qualifies too when its body can reach the
        // family by no name at all and nothing else by a name its captured env
        // binds: it builds no closure and never spells the family, so the
        // `&<family>` the general call binds into the env is never read. Its
        // unit must be one the light paths already run (this unit or a
        // settled loaded module), as for a by-name call.
        if !data.name.as_str().contains(":<") && !self.captured_plain_winner_light_ok(&data, &cf, dispatcher)
        {
            return None;
        }
        if *cf
            .outer_var_reads_cache
            .get_or_init(|| cf.code.reads_outer_vars())
        {
            return None;
        }
        if self.has_wrap_chain(&data) {
            return None;
        }
        let name_sym = data.name;
        let name = name_sym.as_str();
        let empty_fns = crate::opcode::CompiledFns::default();
        let fns = cf.compiled_fns.as_deref().unwrap_or(&empty_fns);
        // Named parameters bind through the named light bind, as for a by-name
        // call of the family (`try_multi_light_call`).
        if cf.named_call_plan.is_some() {
            let name = (name, name_sym);
            return self.call_captured_winner_named_light(&cf, &data.param_defs, name, args, fns);
        }
        if args.iter().any(|a| a.unwrap_varref().is_any_pair_value()) {
            return None;
        }
        if crate::vm::vm_light_aggregate_params::light_slurpy_needs_bare_args(&cf)
            || !self.is_positional_light_call_eligible_where(
                &cf,
                name,
                Self::positional_light_argc(args),
                args,
                None,
                crate::vm::LightBindTrust::Constraints,
            )
        {
            return None;
        }
        if cf.multi_trir.is_some() && crate::vm::multi_trir_enabled() {
            let start = self.stack.len();
            self.stack.extend(args.iter().cloned());
            if let Some(result) = self.try_call_multi_winner_trir(&cf, start, None, fns) {
                return Some(result);
            }
            self.stack.truncate(start);
        }
        Some(self.call_compiled_function_positional_light_verified(
            &cf, args, fns, (name, name_sym), None,
            &crate::runtime::call_site::CallSite::none()))
    }

    /// Whether a non-operator family's winner `data` (compiled body `cf`)
    /// may take the light bind: it is declared at a unit's top level, its
    /// body builds no closure and reaches nothing by the family's name or a
    /// name its captured env binds, and its unit is this one or a settled
    /// loaded module.
    // Cost: O(1) after the body scan is memoized on `cf`.
    fn captured_plain_winner_light_ok(
        &self,
        data: &crate::value::SubData,
        cf: &crate::opcode::CompiledFunction,
        dispatcher: &Value,
    ) -> bool {
        use crate::opcode::ScopeReach;
        let name = data.name;
        // A candidate declared inside a routine closes over that routine's
        // frame (`self` of a method, its lexicals), and a CORE routine over
        // the setting's lexical helpers: only the general call's captured
        // env answers those.
        if name.with_str(str::is_empty)
            || cf.package_is_routine_scoped()
            || cf.code.declared_in_routine
            || cf.code.declared_in_block
            || data.env.get(crate::meta_ns::CORE_ROUTINE_KEY).is_some()
        {
            return false;
        }
        let reach = *cf.names_self_or_closes_cache.get_or_init(|| {
            // A name the candidate's captured scope binds is that scope's to
            // answer; any other resolves from the routine's unit and package,
            // which the light binds enter.
            let declared =
                |n: &str| data.env.contains_key(n) || data.env.contains_key(&format!("&{n}"));
            name.with_str(|n| cf.code.scope_reach(n, declared))
        });
        // A call of its own family resolves like that of any other family of
        // the unit when the unit declares all of it.
        let reaches_only_unit = match reach {
            ScopeReach::Nothing => true,
            ScopeReach::Family => self.unit_declares_whole_family(dispatcher, cf),
            ScopeReach::Scope => false,
        };
        if !reaches_only_unit {
            return false;
        }
        let unit = self.io.unit_of_source_sym(cf.source_file_sym());
        unit == self.current_unit || self.module.unit_is_settled_loaded_module(unit)
    }

    /// Whether the family `dispatcher` dispatches over is the one a call by its
    /// name finds in the unit of its candidate `cf`: every candidate is of that
    /// unit's package and file (another module that extends the family adds
    /// its own to the dispatcher it exports), `add_dispatchee` has added none,
    /// and nothing is wrapped (a `samewith` below goes through the wrapper of
    /// the dispatcher that was called).
    // Cost: O(c), c = candidates; three symbol comparisons each.
    fn unit_declares_whole_family(
        &self,
        dispatcher: &Value,
        cf: &crate::opcode::CompiledFunction,
    ) -> bool {
        let ValueView::Sub(family) = dispatcher.view() else {
            return false;
        };
        if family.routine_cell.has_added_dispatchees() || self.has_wrap_chain(&family) {
            return false;
        }
        let candidates = family
            .env
            .get_sym(crate::symbol::well_known::multi_dispatch_candidates());
        let Some(ValueView::Array(candidates, ..)) = candidates.map(Value::view) else {
            return false;
        };
        candidates.iter().all(|candidate| {
            matches!(candidate.view(), ValueView::Sub(one)
                if one.compiled_routine.as_ref().is_some_and(|one| {
                    one.package_sym() == cf.package_sym()
                        && one.source_file_sym() == cf.source_file_sym()
                })
                && !self.has_wrap_chain(&one))
        })
    }

    /// Whether the innermost samewith context re-dispatches through a multi
    /// dispatcher value of the family `name` (pushed by
    /// `call_captured_multi_winner` around one of its candidates).
    // Cost: O(1), one env probe of the context's dispatcher.
    pub(crate) fn samewith_context_is_family_of(&self, name: Symbol) -> bool {
        self.dispatch
            .samewith_context_stack
            .last()
            .and_then(|ctx| ctx.callable.as_ref())
            .is_some_and(|c| name.with_str(|n| !n.is_empty() && Self::is_family_dispatcher_of(c, n)))
    }
}

/// `add_dispatchee` on a dispatcher code value that captured its family:
/// the dispatcher itself grows (`routine_cell`), so every alias of it --
/// one bound into another unit's scope included -- dispatches to `other`.
// Cost: O(c), c = candidates of `other`.
pub(super) fn grow_captured_dispatcher(data: &crate::value::SubData, other: &Value) {
    if data
        .env
        .get_sym(crate::symbol::well_known::multi_dispatch_candidates())
        .is_none()
    {
        return;
    }
    let other = match other.view() {
        ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Sub(_)) => {
            inner.as_ref().clone()
        }
        _ => other.clone(),
    };
    if let ValueView::Sub(odata) = other.view() {
        match crate::runtime::Interpreter::captured_dispatch_candidates(&odata) {
            Some(candidates) => {
                for candidate in candidates {
                    data.routine_cell.add_dispatchee(candidate);
                }
            }
            None => data.routine_cell.add_dispatchee(other.clone()),
        }
    }
}

/// The multi-candidate registry key `def` is filed under in `proto_key`:
/// `proto/arity` or, with any typed positional, `proto/arity:T1,T2`.
// Cost: O(a), a = parameters of `def`.
fn dispatchee_row_key(proto_key: &str, def: &FunctionDef) -> String {
    let positional: Vec<_> = def
        .param_defs
        .iter()
        .filter(|p| {
            !p.named && (!p.slurpy || p.name == "_capture") && !p.is_capture_subsignature()
        })
        .collect();
    let types: Vec<&str> = positional
        .iter()
        .map(|p| p.type_constraint.as_deref().unwrap_or("Any"))
        .collect();
    if types.iter().any(|t| *t != "Any") {
        format!("{proto_key}/{}:{}", positional.len(), types.join(","))
    } else {
        format!("{proto_key}/{}", positional.len())
    }
}

/// What tells the declaration of a captured candidate from another's: its
/// signature and body, and the file, as a routine loaded from the bytecode
/// cache carries no body to differ by (two modules that export `multi
/// f(Int)`, #23099).
// Cost: O(n), n = AST nodes of the signature and the body.
pub(super) fn captured_declaration_key(data: &crate::value::SubData) -> (u64, Option<crate::symbol::Symbol>) {
    (
        crate::ast::function_body_fingerprint(&data.params, &data.param_defs, &data.body),
        data.source_file,
    )
}

/// A candidate row for the code value `code` as a member of the family
/// `name`: its signature, with the value itself as
/// [`FunctionDef::dispatchee`] so running the row calls the value (and the
/// lexicals it closed over). `None` for a non-`Sub` value.
// Cost: O(a + b), a = parameters of `code`, b = its body (one fingerprint hash).
pub(super) fn dispatchee_function_def(code: &Value, name: &str) -> Option<FunctionDef> {
    let ValueView::Sub(data) = code.view() else {
        return None;
    };
    // Two closures cloned from one literal share params and body; the
    // value's identity keeps them distinct candidates, as in Rakudo, where
    // the multi-registration dedup would otherwise fold them into one.
    let fingerprint = {
        use std::hash::{Hash, Hasher};
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        crate::ast::function_body_fingerprint(&data.params, &data.param_defs, &data.body)
            .hash(&mut hasher);
        data.id.hash(&mut hasher);
        hasher.finish()
    };
    let body_fp_cache = std::sync::OnceLock::new();
    let _ = body_fp_cache.set(fingerprint);
    Some(FunctionDef {
        package: data.package,
        name: Symbol::intern(name),
        params: data.params.clone(),
        param_defs: data.param_defs.clone(),
        // Never run: the row runs `dispatchee`. Selection reads only the
        // signature, and the fingerprint is seeded above.
        body: Vec::new(),
        is_test_assertion: false,
        is_hidden_from_backtrace: false,
        is_cached: false,
        is_rw: data.is_rw,
        is_raw: data.is_raw,
        declarator: crate::ast::RoutineDeclarator::Sub,
        empty_sig: false,
        is_stub: false,
        return_type: None,
        is_default: data
            .env
            .get_sym(crate::symbol::wk::multi_is_default())
            .is_some_and(Value::truthy),
        deprecated_message: None,
        op_prec: None,
        source_file: None,
        source_line: None,
        decl_order: crate::runtime::resolution::next_decl_order(),
        scope_depth: 0,
        is_multi_rule: false,
        parse_order: None,
        compiled: Default::default(),
        dispatchee_host: crate::value::dispatchee_slot(code.clone()),
        body_fp_cache,
        captured_readonly_host: Default::default(),
        body_facts_cache: std::sync::OnceLock::new(),
        composed_role: None,
        routine_host: Default::default(),
    })
}
