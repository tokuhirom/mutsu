use crate::compiled_lazy::RoutineBodySlot;
use super::*;

/// (pre_phasers, enter_phasers, success_queue, failure_queue, post_phasers, body_main)
///
/// `body_main` borrows the input when the block holds no phaser that is
/// split off, which is the common case (a module mainline is hundreds of
/// statements, and copying them on every load was a measurable share of it).
pub(super) type SplitPhasers<'a> = (
    Vec<Stmt>,
    Vec<Stmt>,
    Vec<Stmt>,
    Vec<Stmt>,
    Vec<Stmt>,
    std::borrow::Cow<'a, [Stmt]>,
);

impl Interpreter {




    pub(super) fn split_block_phasers<'a>(&self, stmts: &'a [Stmt]) -> SplitPhasers<'a> {
        if !block_has_split_phasers(stmts) {
            return (
                Vec::new(),
                Vec::new(),
                Vec::new(),
                Vec::new(),
                Vec::new(),
                std::borrow::Cow::Borrowed(stmts),
            );
        }
        let mut pre_ph = Vec::new();
        let mut enter_ph = Vec::new();
        let mut body_main = Vec::new();
        let mut success_queue = Vec::new();
        let mut failure_queue = Vec::new();
        let mut post_ph = Vec::new();
        for stmt in stmts {
            if let Stmt::Phaser { kind, body, .. } = stmt {
                match kind {
                    // PRE/POST keep their original `Stmt::Phaser` node so the
                    // captured `condition` source text survives — every other
                    // kind is reduced to its body, which is all its consumers
                    // need. `phaser_body_and_condition` unwraps them again.
                    PhaserKind::Pre => pre_ph.push(stmt.clone()),
                    PhaserKind::Enter => enter_ph.push(Stmt::Block(body.clone())),
                    PhaserKind::Post | PhaserKind::Leave | PhaserKind::Keep | PhaserKind::Undo => {}
                    _ => body_main.push(stmt.clone()),
                }
            } else {
                body_main.push(stmt.clone());
            }
        }
        // POST phasers in reverse source order
        for stmt in stmts.iter().rev() {
            if let Stmt::Phaser { kind, body, .. } = stmt {
                match kind {
                    PhaserKind::Leave => {
                        success_queue.push(Stmt::Block(body.clone()));
                        failure_queue.push(Stmt::Block(body.clone()));
                    }
                    PhaserKind::Keep => success_queue.push(Stmt::Block(body.clone())),
                    PhaserKind::Undo => failure_queue.push(Stmt::Block(body.clone())),
                    PhaserKind::Post => post_ph.push(stmt.clone()),
                    _ => {}
                }
            }
        }
        (
            pre_ph,
            enter_ph,
            success_queue,
            failure_queue,
            post_ph,
            std::borrow::Cow::Owned(body_main),
        )
    }


    /// A `^lookup`/`^find_method`/`.can` result for a *multi* method is a
    /// dispatcher-shaped Sub: its env carries `__mutsu_lookup_class` /
    /// `__mutsu_lookup_method` but no `__mutsu_lookup_candidate_idx` (a
    /// single resolved candidate carries the idx). The Sub's params/body are
    /// only the first candidate's, so invoking it as a value must not bind
    /// that signature — Raku re-dispatches among the whole candidate family
    /// with the first argument as the invocant. Returns the method name when
    /// `data` has that dispatcher shape.
    pub(crate) fn sub_multi_method_dispatcher_name(data: &crate::value::SubData) -> Option<String> {
        // Symbol-keyed throughout: this runs on EVERY indirect call
        // (`$code(...)`, `.&meth`) on the way to the compiled closure path, and
        // the string-keyed `Env::get` re-interned each literal per call -- three
        // thread-local string hashes for a probe that misses for every ordinary
        // block (#8302).
        //
        // A WhateverCode's callable type is `WhateverCode`, never the `Method`
        // a dispatcher value carries; its compiled code says so without the
        // env probes and string compare below (#13286).
        if data
            .compiled_code
            .as_ref()
            .is_some_and(|cc| cc.is_whatever_code)
        {
            return None;
        }
        // (First of the probes: an ordinary block has no callable type, and the
        // others are not made.)
        match data
            .env
            .get_sym(crate::symbol::well_known::callable_type())
            .map(Value::view)
        {
            Some(ValueView::Str(t)) if t.as_str() == "Method" || t.as_str() == "Submethod" => {}
            _ => return None,
        }
        if data
            .env
            .get_sym(crate::symbol::well_known::lookup_candidate_idx())
            .is_some()
        {
            return None;
        }
        data.env
            .get_sym(crate::symbol::well_known::lookup_class())?;
        match data
            .env
            .get_sym(crate::symbol::well_known::lookup_method())
            .map(Value::view)
        {
            Some(ValueView::Str(m)) => Some(m.to_string()),
            _ => None,
        }
    }

    /// A role-mixed callable (`&foo but R1`, `&foo.^mixin(R1)`) wraps a
    /// Sub/Routine/WeakSub in a `ValueView::Mixin`; every call site that
    /// needs to actually invoke a callable, or decide whether a value IS
    /// one, must look through that wrapper the same way `mixin_iteration_target`
    /// unwraps a Mixin-wrapped collection for `.map`/`.grep` iteration.
    /// Without this, `(1,2,3).map(&double but R1)` either failed a
    /// callable pre-check or died with "Callable expected" once past it
    /// (see `todo/tickets/map-rejects-role-mixed-sub-as-callable.md`).
    pub(crate) fn unwrap_callable_mixin(func: Value) -> Value {
        if let ValueView::Mixin(inner, _) = func.view()
            && matches!(
                inner.view(),
                ValueView::Sub(_) | ValueView::Routine { .. } | ValueView::WeakSub(_)
            )
        {
            inner.as_ref().clone()
        } else {
            func
        }
    }

    /// Whether `captured` -- the candidates a multi dispatcher code value
    /// carries -- are exactly the ones the family `name` resolves to right now.
    /// A compiled candidate is the live one only when the bodies match too: a
    /// later block's own `multi q(Int)` has the same package and name as the
    /// one a closure captured from an earlier block, and is not its candidate.
    // Cost: O(c), c = candidates in the family.
    pub(crate) fn captured_candidates_are_live(&self, name: &str, captured: &[Value]) -> bool {
        captured_match_live(&self.resolve_all_multi_candidates(name), captured)
    }

    /// [`Self::captured_candidates_are_live`] over the per-generation candidate
    /// memo ([`Self::resolve_all_multi_candidates_cached_sym`]): the same live
    /// list, gathered once per name, package context and registry generation
    /// instead of once per call of the dispatcher. A call through an imported
    /// `&name` dispatcher runs this check on every call, and the gather walked
    /// every candidate key of the family each time (#15786).
    // Cost: O(c) on a memo hit, c = candidates in the family; the gather on a miss.
    pub(crate) fn captured_candidates_are_live_memo(
        &mut self,
        name: &str,
        captured: &[Value],
    ) -> bool {
        let live = self.resolve_all_multi_candidates_cached_sym(name, Symbol::intern(name));
        captured_match_live(&live, captured)
    }

    /// Whether every candidate in `captured` is still one of the candidates
    /// the family `name` resolves to right now: the family only GREW since
    /// the dispatcher was captured (a `multi` declared after
    /// `&f.wrap(...)` or `my &g = &f`, which rakudo sees at compile time,
    /// #15925). The same identity test as
    /// [`Self::captured_candidates_are_live`], applied per candidate.
    // Cost: O(c * k), c = live candidates, k = captured candidates.
    pub(crate) fn captured_candidates_are_live_subset(
        &mut self,
        name: &str,
        captured: &[Value],
    ) -> bool {
        let live = self.resolve_all_multi_candidates_cached_sym(name, Symbol::intern(name));
        !captured.is_empty()
            && captured
                .iter()
                .all(|captured| live.iter().any(|live| is_same_candidate(captured, live)))
    }

    /// Whether `v` is a multi dispatcher code value of the family `name`.
    // Cost: O(1).
    pub(crate) fn is_family_dispatcher_of(v: &Value, name: &str) -> bool {
        let ValueView::Sub(data) = v.view() else {
            return false;
        };
        matches!(
            data.env.get("__mutsu_multi_dispatch_name").map(Value::view),
            Some(ValueView::Str(family)) if family.as_ref() == name
        )
    }

    /// A multi dispatcher code value of the family `name` that calling would
    /// send straight back into resolution of `name` (`&trait_mod:<is>`
    /// exported by `sub EXPORT`): either its captured candidates are the live
    /// ones, or a by-name call is already running through a dispatcher of that
    /// family. A by-name call that found no candidate to bind must not retry
    /// through it: the retry resolves the same family again, forever.
    // Cost: O(c), c = candidates in the family.
    pub(crate) fn is_live_family_dispatcher(&self, v: &Value, name: &str) -> bool {
        if !Self::is_family_dispatcher_of(v, name) {
            return false;
        }
        let ValueView::Sub(data) = v.view() else {
            return false;
        };
        if self
            .dispatch
            .family_dispatchers_in_flight
            .contains(&Symbol::intern(name))
        {
            return true;
        }
        data.env
            .get("__mutsu_multi_dispatch_candidates")
            .cloned()
            .and_then(Value::into_array)
            .is_some_and(|(candidates, _)| self.captured_candidates_are_live(name, &candidates))
    }

    /// A Junction argument that no candidate of a captured family takes as a
    /// whole is autothreaded, one call of the family per eigenstate -- as a
    /// by-name call of a registry multi threads it. `None` when no argument
    /// is a Junction, or some candidate accepts it (`Mu`, `Junction`, a
    /// slurpy).
    // Cost: O(c * p) to decide, c = candidates, p = parameters; then one
    // dispatch per eigenstate of the threaded Junction.
    fn autothread_captured_candidates(
        &mut self,
        func: &Value,
        candidates: &[Value],
        family_name: Option<&str>,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let junction_indices: Vec<usize> = args
            .iter()
            .enumerate()
            .filter(|(_, v)| Self::extract_junction_from_arg(v).is_some())
            .map(|(i, _)| i)
            .collect();
        if junction_indices.is_empty()
            || family_name.is_some_and(Self::core_candidate_takes_junction)
        {
            return Ok(None);
        }
        let mut seen_candidate = false;
        for candidate in candidates {
            let ValueView::Sub(data) = candidate.view() else {
                continue;
            };
            seen_candidate = true;
            if self
                .autothread_indices_for_params(args, &junction_indices, &data.param_defs)
                .is_empty()
            {
                return Ok(None);
            }
        }
        if !seen_candidate {
            return Ok(None);
        }
        let idx = self.pick_autothread_junction_index(args, &junction_indices);
        let Some((kind, values, pair_key)) = Self::extract_junction_from_arg(&args[idx]) else {
            return Ok(None);
        };
        let mut results = Vec::with_capacity(values.len());
        for eigenstate in values.iter() {
            let mut threaded = args.to_vec();
            threaded[idx] = match &pair_key {
                Some(key) => Value::pair(key.clone(), eigenstate.clone()),
                None => eigenstate.clone(),
            };
            results.push(self.call_captured_candidates(func, candidates, family_name, threaded)?);
        }
        Ok(Some(Value::junction(kind, results)))
    }

    /// Dispatch `call_args` over the candidates `candidates` of the
    /// captured-candidate dispatcher `func` (family `family_name`), ranked as
    /// a by-name call ranks them (#12474), without resolving the family by
    /// name: the `{*}` of a proto the dispatcher ran (ADR-8751 stage 2), or a
    /// call made where the family is out of scope.
    // Cost: O(c * p), c = candidates, p = parameters bound per candidate.
    pub(crate) fn call_captured_candidates(
        &mut self,
        func: &Value,
        candidates: &[Value],
        family_name: Option<&str>,
        call_args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let bare = std::mem::take(&mut self.dispatch.value_call_bare_args);
        if let Some(threaded) =
            self.autothread_captured_candidates(func, candidates, family_name, &call_args)?
        {
            return Ok(threaded);
        }
        // The call site's argument sources serve both the candidate ranking
        // below (a variable argument prefers an `is rw` candidate) and the
        // winner's binding. The ranking's trial binds may consume them, and
        // an `is rw` winner then saw a variable argument as a bare value
        // (Red's CHECK-built templates calling an imported `infix:<lt>`), so
        // they are handed to the winner again.
        let arg_sources = self.dispatch.take_pending_call_arg_sources_shared();
        self.dispatch.set_pending_call_arg_sources_shared(arg_sources.clone());
        let picked = self.pick_captured_multi_candidate(
            family_name.unwrap_or(""),
            candidates,
            &call_args,
        )?;
        self.with_bare_call(bare, |vm| {
            vm.run_captured_pick(func, candidates, family_name, call_args, arg_sources, picked)
        })
    }

    /// Call `args` through `plan`, the plan an earlier call of the dispatcher
    /// `func` (`data`) with the same argument types reached.
    // Cost: the plan's value checks plus the winner's call.
    pub(crate) fn call_captured_plan(
        &mut self,
        func: &Value,
        data: &crate::value::SubData,
        plan: &super::multi_dispatch_plan::BareMultiPlan,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let bare = std::mem::take(&mut self.dispatch.value_call_bare_args);
        self.reify_map_grep_seq_args(&args)?;
        let family = data
            .env
            .get_sym(crate::symbol::well_known::multi_dispatch_name())
            .cloned();
        let family = match family.as_ref().map(Value::view) {
            Some(ValueView::Str(n)) => n.to_string(),
            _ => String::new(),
        };
        #[cfg(debug_assertions)]
        self.debug_check_imported_plan(data, &family, &args, plan);
        let arg_sources = self.dispatch.take_pending_call_arg_sources_shared();
        self.dispatch.set_pending_call_arg_sources_shared(arg_sources.clone());
        let winner = self.run_captured_plan(&family, &args, plan)?;
        let picked = Self::captured_pick_of(winner);
        let candidates = match picked {
            Some(_) => Vec::new(),
            None => Self::captured_dispatch_candidates(data).unwrap_or_default(),
        };
        self.with_bare_call(bare, |vm| {
            vm.run_captured_pick(func, &candidates, Some(&family), args, arg_sources, picked)
        })
    }

    /// The call half of [`Self::call_captured_candidates`]: run the picked
    /// winner, or what answers a call no candidate takes.
    // Cost: the callee's call.
    fn run_captured_pick(
        &mut self,
        func: &Value,
        candidates: &[Value],
        family_name: Option<&str>,
        call_args: Vec<Value>,
        arg_sources: Option<std::sync::Arc<crate::opcode::ArgSourceNames>>,
        picked: Option<(Value, super::MultiRemaining, bool)>,
    ) -> Result<Value, RuntimeError> {
        if let Some((candidate, remaining, key_decided)) = picked {
            // A named argument the proto does not declare is refused, though
            // the candidate takes it. Positionals are not counted again: the
            // proto is looked up only for the rarer call that has names.
            if call_args.iter().any(|arg| matches!(arg.view(), ValueView::Pair(..)))
                && let Some(refusal) = self.proto_arity_refusal(func, &call_args)
            {
                return Err(refusal);
            }
            self.dispatch.set_pending_call_arg_sources_shared(arg_sources.clone());
            // An imported increment candidate joins the native increment's
            // core candidates and takes the call only when it out-ranks them,
            // as a registry candidate does (ADR-8751 stage 2).
            if let Some(family) = family_name
                && let Some(op) =
                    crate::runtime::native_increment_dispatch::IncrementOp::from_routine_name(
                        family,
                    )
                && let [arg] = call_args.as_slice()
                && let ValueView::Sub(data) = candidate.view()
                && let Some(def) = self
                    .module
                    .lexical_operator_candidate_defs
                    .get(&data.id)
                    .cloned()
                && self.core_increment_wins_over(&def, &call_args)
            {
                return self.run_core_increment(op, arg);
            }
            return self.call_captured_multi_winner(
                family_name.unwrap_or(""),
                candidate,
                remaining,
                call_args,
                func.clone(),
                key_decided,
            );
        }
        // User candidates of a built-in operator add to it: a call none of
        // them accepts is the operator's own (ADR-8751 stage 2).
        if let Some(family) = family_name
            && let ValueView::Sub(data) = func.view()
            && data
                .env
                .get_sym(crate::symbol::wk::multi_dispatch_builtin_fallback())
                .is_some()
        {
            return self.call_builtin_operator(family, &call_args);
        }
        // None of the captured candidates accepts the call. For a family
        // that is X::Multi::NoMatch, not the first candidate's own
        // binding error: a caller that treats "no candidate" as "try
        // something else" (a trait application through an imported
        // `&trait_mod:<is>`) tells the two apart by it. A lone candidate is
        // a family too: binding it directly would skip the dispatch-only
        // checks (an `atomicint $t is rw` candidate refuses a plain `Int`
        // variable, #20221).
        if let Some(refusal) = self.proto_arity_refusal(func, &call_args) {
            return Err(refusal);
        }
        if !candidates.is_empty()
            && let Some(family) = family_name
        {
            return Err(self.multi_no_match_error(family, &call_args));
        }
        if let Some(candidate) = candidates.first() {
            let candidate = self.caches.bind_family_dispatcher(candidate, family_name, func);
            self.dispatch.set_pending_call_arg_sources_shared(arg_sources);
            return self.call_sub_value(candidate, call_args);
        }
        Err(self.multi_no_match_error(family_name.unwrap_or(""), &call_args))
    }

    /// The winner among the candidates `candidates` of the captured-candidate
    /// dispatcher `func` (family `family`) for `args`, called as a multi
    /// candidate (a `callsame` in it reaches the next one, and past the last
    /// the built-in operator), or `None` when none accepts them: the user
    /// candidates of a built-in operator a block-scoped `use` imported, which
    /// decline to the operator's own body (ADR-8751 stage 2).
    // Cost: O(c * p) to rank, c = candidates, p = parameters bound per
    // candidate, plus the winner's call.
    pub(crate) fn try_captured_candidates(
        &mut self,
        func: &Value,
        candidates: &[Value],
        family: &str,
        args: Vec<Value>,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some((candidate, remaining, key_decided)) =
            self.pick_captured_multi_candidate(family, candidates, &args)?
        else {
            return Ok(None);
        };
        // The winner joins the operator's core candidates and takes the call
        // only when it out-narrows them, as a registry candidate does
        // (ADR-0071). A family that shadows the built-in (a `proto`, or a
        // plain `sub infix:<op>` the block imported) has no core candidate
        // to rank against: its own candidates are the only ones.
        let shadows_core = matches!(func.view(), ValueView::Sub(f)
            if f.env.contains_key_sym(crate::symbol::wk::multi_dispatch_proto_shadows_core()));
        if !shadows_core
            && let [left, right] = args.as_slice()
            && let ValueView::Sub(data) = candidate.view()
            && let Some(def) = self
                .module
                .lexical_operator_candidate_defs
                .get(&data.id)
                .cloned()
                .or_else(|| Some(definition_of_captured_candidate(&data)))
        {
            // Rank the operands as the values they hold: a `WrapVarRef`-tagged
            // variable operand (`@l ⊆ @r` compiled as an `InfixFunc`) is not
            // a type the core candidates' constraints can match.
            let left = &super::types::unwrap_varref_value(left.clone());
            let right = &super::types::unwrap_varref_value(right.clone());
            match self.core_infix_captured_verdict(family, &def, left, right) {
                super::native_infix_dispatch::CoreInfixVerdict::Core => return Ok(None),
                super::native_infix_dispatch::CoreInfixVerdict::Tie(core) => {
                    return Err(self.core_infix_tie_error(family, &def, core, left, right));
                }
                super::native_infix_dispatch::CoreInfixVerdict::User => {}
            }
        }
        self.call_captured_multi_winner(family, candidate, remaining, args, func.clone(), key_decided)
            .map(Some)
    }


    /// The built-in operator `name` (`infix:<+>`, `prefix:<->`) itself,
    /// without the user candidates a by-name call would also consider: the
    /// fallback of a dispatcher over imported candidates of the operator,
    /// whose own `&name` binding a by-name call would find again.
    // Cost: the operator's own cost.
    // Cost: O(1) plus the operator's own work.
    fn call_builtin_operator(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // The built-in operator's own evaluation (it may compile the operator
        // as an expression) must not dispatch back to the user candidates that
        // fell back to it.
        self.module.builtin_op_fallback_depth += 1;
        let result = self.call_builtin_operator_inner(name, args);
        self.module.builtin_op_fallback_depth -= 1;
        result
    }

    fn call_builtin_operator_inner(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if let Some(op) = name.strip_prefix("infix:<").and_then(|s| s.strip_suffix('>')) {
            let op = Self::normalize_unicode_infix(op);
            if let Some(result) = self.core_plain_infix_body(op, args) {
                return result;
            }
            return self.call_infix_routine(op, args);
        }
        if let Some(op) = crate::runtime::native_increment_dispatch::IncrementOp::from_routine_name(name)
            && let [arg] = args
        {
            return self.run_core_increment(op, arg);
        }
        if let Some(op) = name.strip_prefix("prefix:<").and_then(|s| s.strip_suffix('>'))
            && let [arg] = args
            && let Some(result) = self.core_prefix_op(op, arg)
        {
            return result;
        }
        if let Some(op) = name.strip_prefix("postfix:<").and_then(|s| s.strip_suffix('>'))
            && let [arg] = args
            && let Some(result) = self.core_postfix_op(op, arg)
        {
            return result;
        }
        match name {
            "postcircumfix:<[ ]>" => return self.builtin_postcircumfix_subscript(args, true),
            "postcircumfix:<{ }>" => return self.builtin_postcircumfix_subscript(args, false),
            "postcircumfix:<[; ]>" => return self.builtin_postcircumfix_multidim(args),
            _ => {}
        }
        // A derived dispatcher of a built-in routine that is no operator
        // (`&say.clone.derive_dispatcher`) falls back to the routine itself.
        if Self::is_builtin_function(name) {
            return self.call_function(name, args.to_vec());
        }
        // A core routine the builtin arms answer beyond that list (`await`,
        // `sleep`); the arms raise X::Multi::NoMatch for a name they do not
        // serve.
        if Self::is_builtin_routine_name(name) {
            self.reify_map_grep_seq_args(args)?;
            return self.call_function_arms(name, args.to_vec(), None);
        }
        Err(self.multi_no_match_error(name, args))
    }

    /// The `{*}` of a proto a captured-candidate dispatcher ran
    /// ([`crate::runtime::dispatch_state::DispatchState::push_proto_dispatch_frame_over`]): `args` go to that
    /// dispatcher's own candidates (ADR-8751 stage 2).
    // Cost: O(c * p), as [`Self::call_captured_candidates`].
    pub(crate) fn call_proto_frame_dispatcher(
        &mut self,
        dispatcher: &Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Sub(data) = dispatcher.view() else {
            return self.call_sub_value(dispatcher.clone(), args);
        };
        let candidates: Vec<Value> = Self::captured_dispatch_candidates(&data).unwrap_or_default();
        let family = match data.env.get("__mutsu_multi_dispatch_name").map(Value::view) {
            Some(ValueView::Str(name)) => Some(name.to_string()),
            _ => None,
        };
        self.call_captured_candidates(dispatcher, &candidates, family.as_deref(), args)
    }

    /// Call a code object from native code. A plain Block hands back the
    /// container its tail denotes; only the lvalue-assignment path
    /// (`in_lvalue_assignment`) wants that container, so every other native
    /// caller (`splice`/`sort`/`reduce` callbacks, ...) reads the value.
    // Cost: O(1) plus the call.
    pub(crate) fn call_sub_value(
        &mut self,
        func: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // A callable in an item (`$(&f)`) is called as itself.
        let func = func.into_descalarized();
        let is_block = !self.in_lvalue_assignment
            && matches!(func.view(), ValueView::Sub(ref d)
                if d.is_bare_block || d.compiled_code.as_ref().is_some_and(|cc| !cc.is_routine));
        if is_block && let Some(result) = self.try_native_call_closure_light(&func, &args) {
            return result;
        }
        let result = self.call_sub_value_container(func, args)?;
        Ok(if is_block {
            result.deref_container()
        } else {
            result
        })
    }

    /// [`Self::call_sub_value`] without the Block decont: the container a
    /// Block's tail denotes comes back as it is.
    pub(crate) fn call_sub_value_container(
        &mut self,
        func: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // For the call made below, not for what is run on the way to it.
        let bare = std::mem::take(&mut self.dispatch.value_call_bare_args);
        // ADR-0058: a slurpy parameter FLATTENS a `Seq` argument
        // (`{ [+] @_ } o *.map(* * 2)` sums the mapped elements, not the Seq),
        // and the binder reads those elements through pure code. Pull a
        // still-deferred `.map`/`.grep` argument here rather than teaching
        // every binding shape about it. A `MapGrep` source is always finite
        // (its items were materialized at the `.map` call), so this cannot
        // hang; it costs raku's argument-position laziness, which mutsu never
        // had for `.map` anyway.
        self.reify_map_grep_seq_args(&args)?;
        let func = func.into_descalarized();
        // The routine as called, roles and all: a native routine's `Native`
        // role attributes live on its mixin (ADR-22471 D1).
        let called = func.clone();
        let func = Self::unwrap_callable_mixin(func);
        // A native/accessor Method object runs its own candidate, not
        // whatever the invocant's class overrides it with (#10344).
        if let Some(result) = self.try_call_bound_method_object(&func, &args) {
            return result;
        }
        // A `Method`/`Submethod` object (`.^find_method`, `.^method_table`)
        // used as a plain callable -- e.g. as a `.wrap` wrapper, which the
        // wrap chain invokes through here -- runs the callable it carries,
        // the same one `CALL-ME` invokes. A multi dispatcher carries none and
        // is left to the paths below.
        let method_callable = match func.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::sym_in!(class_name, "Method" | "Submethod") => {
                attributes.as_map().get(crate::sym!("__mutsu_method_callable")).cloned()
            }
            _ => None,
        };
        let func = method_callable.unwrap_or(func);
        // Upgrade WeakSub to Sub transparently
        let func = match func.view() {
            ValueView::WeakSub(weak) => match weak.upgrade() {
                Some(strong) => Value::sub_value(strong),
                None => return Err(RuntimeError::new("Callable has been freed")),
            },
            _ => func,
        };
        if let ValueView::Routine {
            package,
            name,
            is_regex,
            ..
        } = func.view()
        {
            // A core routine is wrapped by name: its code object runs the
            // same chain a call by name does.
            if !is_regex && let Some(wrapped) = self.wrapped_core_routine(package, name) {
                return self.call_sub_value(wrapped, args);
            }
            // A plain builtin operator's routine value (`&[cmp]` handed to
            // `min`/`max`/`sort` as a comparator) runs the operator body
            // directly when nothing overrides it, instead of re-resolving
            // the name on every call (~11k Ir per comparison).
            if !is_regex
                && let Some(res) = self.try_plain_infix_routine_value(package, name, &args)
            {
                return res;
            }
            if !is_regex && let Some(result) = self.call_synonym_grown_candidate(name, &args) {
                return result;
            }
            // A Junction argument threads as in `vm_call_on_value_at`.
            if !is_regex
                && let Some((kind, calls)) = self.core_routine_value_threads(package, name, &args)
            {
                let mut results = Vec::with_capacity(calls.len());
                for threaded in calls {
                    results.push(self.call_sub_value(func.clone(), threaded)?);
                }
                return Ok(Value::junction(kind, results));
            }
            if !is_regex
                && let Some(result) = self.call_shadowed_core_routine(package, name, &args)
            {
                return result;
            }
            // A token/rule method value called with a cursor (`$meth($c)`,
            // e.g. from a custom grammar HOW's `find_method` wrapper) runs
            // the token at the cursor position and returns a Match.
            if is_regex
                && let Some(res) = self.try_call_token_method_value(package, name.as_str(), &args)
            {
                return res;
            }
            // A method value of one of `Match`'s late rows (ADR-11276 §9.227;
            // the cursor protocol's `Match.^lookup("!cursor_init")`, #7883) is a
            // METHOD, and `Match` is a builtin type with no `registry().classes`
            // entry -- so the `has_class` method-dispatch fallback further down
            // never fires for it and the name fell through to "Unknown
            // function". Re-dispatch it on its first argument, which is the
            // type object the cursor belongs to.
            if !args.is_empty()
                && crate::builtins::method_table::owner_declares_late(crate::sym!("Match"), name)
            {
                let mut args = args;
                let invocant = args.remove(0);
                return self.call_method_with_values(invocant, name.as_str(), args);
            }
            // A method an enum has of its own (`Mon.can('key')[0]`): a role's,
            // which is neither a class nor a catalog type.
            if !args.is_empty() && package == crate::sym!("Enumeration") {
                let mut args = args;
                let invocant = args.remove(0);
                return self.call_method_with_values(invocant, name.as_str(), args);
            }
            if !crate::qualified::is_global_package(package) {
                let fq = crate::qualified::qualified_text(package, name)
                    .as_str()
                    .to_string();
                if self.resolve_function(&fq).is_some() {
                    return self.call_function(&fq, args);
                }
            }
            // A native method object of a core type (`Map.^lookup('new')`,
            // `Map.^lookup('raku')`): it has no registry class, and a core
            // routine of the same name (`keys`) is not the method, so it
            // dispatches on its invocant here, ahead of the function lookup.
            // The native constructor / qualified native method is used, not
            // `invocant.name`: a subclass overriding it by calling this object
            // (`method new(|c) { &new(self, |c) }`) would re-enter itself.
            // The catalog probe is O(1); `is_builtin_type_method` walks the
            // type's ancestors, so it only runs for a package that is a core
            // type at all.
            if !args.is_empty()
                && !self.types.has_class(package.as_str())
                && crate::builtin_types::catalog::builtin_type_info(package.as_str()).is_some()
            {
                let pkg = package.resolve();
                let method = name.resolve();
                // A method of a core type with no catalog row (`Match.pos`,
                // `.from`, `.orig`) still dispatches on an invocant of that type.
                if self.types.is_builtin_type_method(&pkg, &method)
                    || self.type_matches_value(&pkg, &args[0])
                {
                    let mut args = args;
                    let invocant = args.remove(0);
                    // A role mixed into a native value (`my %h does R`, whose
                    // `R` overrides `AT-KEY`): the method object names the
                    // core type's own method, so it runs on the native base,
                    // not through the override that called it (WriteOnceHash's
                    // `my &AT-KEY := ::?CLASS.^find_method('AT-KEY')`).
                    if matches!(invocant.view(), ValueView::Mixin(..))
                        && let Some(result) = self.mixin_base_native_entry(&invocant, &method, &args)
                    {
                        return result;
                    }
                    return match invocant.view() {
                        ValueView::Package(_) if method == "new" => {
                            self.dispatch_native_new(invocant, args)
                        }
                        _ => self.call_method_with_values(invocant, &method, args),
                    };
                }
            }
            let name_str = name.resolve();
            if self.resolve_function(&name_str).is_some()
                || self.has_proto(&name_str)
                || self.has_multi_candidates(&name_str)
            {
                return self.call_function(&name_str, args);
            }
            // A method object of `Mu` itself (`Mu.^lookup('clone')`) runs Mu's
            // own row on its invocant, not whatever the invocant's class
            // declares under that name: `Mu.clone` of a Block shares its
            // `state` scope where `Block.clone` starts a fresh one (#15897).
            if package == crate::sym!("Mu")
                && let Some((invocant, rest)) = args.split_first()
                && let Some(result) = crate::builtins::method_table::invoke_owner(
                    self,
                    &["Mu"],
                    &name_str,
                    rest,
                    || invocant.clone(),
                )
            {
                return result;
            }
            // Method dispatch fallback for &?ROUTINE.dispatcher()(self, ...)
            // Only use this when the package is a known class.
            let pkg = package.resolve();
            if !args.is_empty()
                && !crate::qualified::is_global_package(crate::qualified::known_symbol(&pkg))
                && self.types.has_class(&pkg)
            {
                let invocant = args[0].clone();
                let method_args = args[1..].to_vec();
                return self.call_method_with_values(invocant, &name_str, method_args);
            }
            return self.call_function(&name_str, args);
        }
        if let ValueView::Junction { kind, values } = func.view() {
            let mut results = Vec::with_capacity(values.len());
            for callable in values.iter() {
                results.push(self.call_sub_value(callable.clone(), args.clone())?);
            }
            return Ok(Value::junction(kind, results));
        }
        if let ValueView::Sub(data) = func.view() {
            // The terminal of a search below the wrappers of a regex.
            if let Some(first) = self.run_wrapped_search_terminal(&data.env, args.first()) {
                return first;
            }
            // The terminal of a wrapped regex value (`$str ~~ &g`).
            if let Some(regex) = Self::wrapped_regex_of_terminal(&data.env) {
                return Ok(self.run_wrapped_regex_terminal(&regex, args.first()));
            }
            // The terminal of a wrapped grammar token/rule/regex is a
            // synthetic Sub created by `regex_token_method`. It must bypass
            // ordinary Sub binding and run the token against the cursor that
            // the wrapper received; `callsame` has already advanced to this
            // terminal through the normal wrap-dispatch frame.
            let token_terminal = data
                .env
                .get_sym(crate::sym!("__mutsu_token_method_wrapper_package"))
                .and_then(|pkg| pkg.as_str())
                .zip(
                    data.env
                        .get_sym(crate::sym!("__mutsu_token_method_wrapper_name"))
                        .and_then(|name| name.as_str()),
                )
                .map(|(pkg, name)| (pkg.to_string(), name.to_string()));
            if let Some((pkg, name)) = token_terminal {
                // A wrapped `.parse` start rule: re-run the whole parse.
                if let Some(method) = data
                    .env
                    .get_sym(crate::sym!("__mutsu_token_method_wrapper_parse_method"))
                    .and_then(|m| m.as_str())
                    .and_then(super::GrammarParse::of)
                {
                    let (parse_args, cp_position): (Vec<Value>, Option<(usize, bool)>) = match data
                        .env
                        .get_sym(crate::sym!("__mutsu_token_method_wrapper_parse_args"))
                        .map(Value::view)
                    {
                        Some(ValueView::Array(items, _)) => {
                            (items.iter().cloned().collect(), None)
                        }
                        Some(ValueView::Capture { positional, named }) => {
                            let position = named
                                .get("cp-position")
                                .and_then(Value::as_int)
                                .and_then(|pos| usize::try_from(pos).ok());
                            let anchored = named
                                .get("anchored")
                                .is_some_and(|value| matches!(value.view(), ValueView::Bool(true)));
                            (positional.to_vec(), position.map(|pos| (pos, anchored)))
                        }
                        _ => (Vec::new(), None),
                    };
                    let parsed = self.run_wrapped_start_rule_terminal(
                        &pkg,
                        method,
                        &parse_args,
                        cp_position,
                    )?;
                    return Ok(crate::runtime::regex::regex_token_method::token_wrap_result_or_failure(
                        &pkg,
                        args.first(),
                        parsed,
                    ));
                }
                let Some(cursor) = args.first() else {
                    return Ok(Value::NIL);
                };
                let Some((orig, pos, _)) = crate::runtime::regex::regex_cursor::cursor_call_position(cursor) else {
                    return Ok(Value::NIL);
                };
                // The cursor's own subject when it has one, so a wrapped
                // recursion runs every level against one target (#11404).
                let target = cursor
                    .match_target()
                    .unwrap_or_else(|| crate::value::regex_caps::MatchTarget::new(&orig));
                let matched = self.run_token_method_on_target(
                    crate::symbol::Symbol::intern(&pkg),
                    &name,
                    &args[1..],
                    target,
                    pos,
                )?;
                return Ok(crate::runtime::regex::regex_token_method::token_wrap_result_or_failure(
                    &pkg,
                    args.first(),
                    matched,
                ));
            }
            // Multi-method dispatcher Sub (`^find_method`/`.can` on a multi):
            // re-dispatch with args[0] as invocant instead of binding the
            // first candidate's signature (see sub_multi_method_dispatcher_name).
            if !args.is_empty()
                && let Some(meth) = Self::sub_multi_method_dispatcher_name(&data)
            {
                let mut args = args;
                let invocant = args.remove(0);
                return self.call_method_with_values(invocant, &meth, args);
            }
            // Check for wrap chain — if wrappers exist, dispatch through them.
            // A callsame/callwith invocation of the original (or an inner
            // wrapper) sets `wrap_skip_once` so exactly that call runs the sub
            // directly; a fresh named call — including a *recursive* one from
            // inside the original body — re-enters the chain like Raku does.
            let skip_chain_once = self.dispatch.wrap_skip_once.take() == Some(data.id);
            if !skip_chain_once
                && let Some(chain) = self.wrap_chain_of(&data)
                && !chain.is_empty()
                // A nextcallee-returned wrappee is a direct code body: it
                // must not re-enter the wrapper chain.
                && !crate::runtime::code_do_attr::is_direct(&data)
            {
                let (sanitized_args, callsite_line) = self.sanitize_call_args(&args);
                self.test_pending_callsite_line = callsite_line;
                // A native routine whose chain is only the pinned NativeCall's
                // `$!do` replacement closure: the VM does that closure's work
                // (ADR-22471 D1).
                if let [(crate::runtime::code_do_attr::DO_BODY_HANDLE, body)] = chain.as_slice()
                    && let Some(result) = self.try_native_call_intrinsic(&called, body, &sanitized_args)
                {
                    return result;
                }
                // The wrappers of a routine primed by `.assuming` receive the
                // whole argument list, and so does the original: its primers
                // are used up here.
                let mut data = data.clone();
                let sanitized_args = if data.assumed_positional.is_empty()
                    && data.assumed_named.is_empty()
                {
                    sanitized_args
                } else {
                    let merged = self.merge_assumed_args(&data, sanitized_args);
                    let unprimed = crate::gc::Gc::make_mut(&mut data);
                    unprimed.assumed_positional.clear();
                    unprimed.assumed_named.clear();
                    merged
                };
                // Build remaining list: inner wrappers then original sub
                // chain is ordered inner-to-outer (last = outermost), so:
                // outermost is last, we call it; remaining = [inner..., original]
                let outermost = chain.last().unwrap().1.clone();
                let mut remaining: Vec<Value> = Vec::new();
                // Add wrappers from second-to-last down to first (inner order)
                for i in (0..chain.len() - 1).rev() {
                    remaining.push(chain[i].1.clone());
                }
                // Add the original sub at the end
                remaining.push(Value::sub_value(data.clone()));
                let frame = super::WrapDispatchFrame {
                    sub_id: crate::runtime::accessors_state::wrap_frame_id(&data),
                    remaining,
                    args: sanitized_args.clone(),
                    arg_sources: self.dispatch.pending_call_arg_sources().cloned(),
                    dispatch_token: 0,
                };
                self.dispatch.push_wrap_dispatch_frame(frame);
                let result = self.call_method_wrapper(outermost, sanitized_args);
                self.dispatch.pop_wrap_dispatch_frame();
                return result;
            }
            let (sanitized_args, callsite_line) = self.sanitize_call_args(&args);
            self.test_pending_callsite_line = callsite_line;
            // The arguments with `.assuming`'s primers merged in, for the
            // branches below that call something else. The compiled body
            // (`call_compiled_closure`) merges them itself, so it is handed the
            // call's own arguments: merging twice passed an assumed argument
            // twice (`@a.first(&f.assuming(*, 2))`, #20308).
            let own_sources = self.dispatch.pending_call_arg_sources_handle();
            let call_args = self.merge_assumed_args(&data, sanitized_args.clone());
            // A `.assuming`-primed `Method` object: the merged arguments
            // (invocant first) go to the object's own `CALL-ME`.
            if let Some(callee) = data
                .env
                .get_sym(crate::symbol::wk::assuming_callee_marker())
                .cloned()
            {
                // At once, as the VM's value call does, not through the
                // instance cascade in front of `CALL-ME`.
                if let Some(result) = self.try_call_method_object_value(&callee, &call_args) {
                    return result;
                }
                return self.try_compiled_method_or_interpret(callee, "CALL-ME", call_args);
            }
            // A CORE routine value (`&CORE::name`) runs the built-in, never a
            // same-named declaration of the program.
            if let Some(ValueView::Str(core_name)) = data
                .env
                .get_sym(crate::sym!(crate::meta_ns::CORE_ROUTINE_KEY))
                .map(Value::view)
            {
                return self.call_core_routine(&core_name, call_args);
            }
            // Routine wrapper from .assuming() on a multi-dispatch sub
            if let Some(ValueView::Str(routine_name)) =
                data.env.get_sym(crate::sym!("__mutsu_routine_name")).map(Value::view)
            {
                return self.call_function(&routine_name, call_args);
            }
            // Multi-dispatch dispatcher: captured multi candidates from resolve_code_var
            if let Some(candidates) = Self::captured_dispatch_candidates(&data) {
                // The import lane's key: only the direct captured dispatch
                // below may record under it (ADR-18580 Amendment 2).
                let armed = self
                    .caches
                    .imported_multi
                    .armed
                    .take()
                    .filter(|key| std::ptr::eq(key.dispatcher.as_ptr(), crate::gc::Gc::as_ptr(&data)));
                let func_for_family = func.clone();
                let family_name = match data.env.get_sym(crate::sym!("__mutsu_multi_dispatch_name")).map(Value::view)
                {
                    Some(ValueView::Str(n)) => Some(n.to_string()),
                    _ => None,
                };
                let mut shadowed = false;
                if let Some(ValueView::Str(name)) =
                    data.env.get_sym(crate::sym!("__mutsu_multi_dispatch_name")).map(Value::view)
                {
                    use super::captured_by_name_route::ByNameRoute;
                    let route;
                    (route, shadowed) = self.captured_by_name_route(&data, &name, &candidates);
                    // By name throughout: a family spelled like a core routine
                    // (`unlink`) must not reach the built-in arm of
                    // `call_function`.
                    match route {
                        Some(ByNameRoute::Live) => {
                            self.dispatch.value_call_bare_args = bare;
                            return self.call_user_family_by_name(&name, call_args);
                        }
                        Some(ByNameRoute::Grown) => {
                            self.dispatch.grown_family_dispatch.push(data.id);
                            self.dispatch.value_call_bare_args = bare;
                            let result = self.call_user_family_by_name(&name, call_args);
                            self.dispatch.grown_family_dispatch.pop();
                            return result;
                        }
                        Some(ByNameRoute::Named(qname)) => {
                            self.dispatch.value_call_bare_args = bare;
                            return self.call_user_family_by_name(qname.as_str(), call_args);
                        }
                        Some(ByNameRoute::InUnit(unit)) => {
                            let saved_unit = std::mem::replace(&mut self.current_unit, unit);
                            self.dispatch.value_call_bare_args = bare;
                            let result = self.call_user_family_by_name(&name, call_args);
                            self.current_unit = saved_unit;
                            return result;
                        }
                        None => {}
                    }
                }
                // A proto that does more than dispatch runs first; its `{*}`
                // comes back to the captured candidates (ADR-8751 stage 2).
                if let Some(proto) = data.env.get_sym(crate::symbol::wk::multi_dispatch_proto()).cloned()
                {
                    self.dispatch.push_proto_dispatch_frame_over(
                        family_name.clone().unwrap_or_default(),
                        call_args.clone(),
                        func_for_family,
                    );
                    let result = self.call_sub_value(proto, call_args);
                    self.dispatch.pop_proto_dispatch_frame();
                    return result;
                }
                if !candidates.is_empty() {
                    self.caches.imported_multi.granted = armed.filter(|_| {
                        !shadowed && family_name.as_deref().is_some_and(|f| !f.contains(":<"))
                            && data.routine_cell.added_dispatchees().is_empty()
                    });
                    self.dispatch.value_call_bare_args = bare;
                    return self.call_captured_candidates(
                        &func_for_family,
                        &candidates,
                        family_name.as_deref(),
                        call_args,
                    );
                }
            }
            // The identity function `[∘]` yields for an empty operand list.
            // Rakudo's is a one-positional block, so it rejects a wrong arity
            // exactly as `-> $x { $x }` would.
            if data
                .env
                .contains_key(crate::runtime::utils::IDENTITY_CALLABLE_MARKER)
            {
                let mut positionals = call_args.into_iter().filter(|a| {
                    !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..))
                });
                let first = positionals.next();
                let extra = positionals.count();
                return match (first, extra) {
                    (Some(v), 0) => Ok(v),
                    (None, _) => Err(RuntimeError::new(
                        "Too few positionals passed; expected 1 argument but got 0",
                    )),
                    (Some(_), n) => Err(RuntimeError::new(format!(
                        "Too many positionals passed; expected 1 argument but got {}",
                        n + 1
                    ))),
                };
            }
            if let (Some(left), Some(right)) = (
                data.env.get_sym(crate::sym!("__mutsu_compose_left")).cloned(),
                data.env.get_sym(crate::sym!("__mutsu_compose_right")).cloned(),
            ) {
                // `Variable.willdo(&left)`.
                if let Some(held) = self.willdo_operand(&right) {
                    return self.call_sub_value(left, vec![held]);
                }
                let right_result = self.call_sub_value(right, call_args)?;
                // ADR-0058: `composed_result_to_args` spreads a `Seq` result
                // into the left callable's arguments by reading its elements
                // through pure code, so a still-deferred `.map`/`.grep` result
                // (`{ [+] @_ } o *.map(* * 2)`) has to run its callback first.
                self.reify_map_grep_seq(&right_result)?;
                let (left_params, left_param_defs) = self.callable_signature(&left);
                let left_variadic = left_param_defs
                    .iter()
                    .any(|pd| pd.slurpy && !pd.named && !pd.name.starts_with('%'));
                let left_expects_single = match left.view() {
                    ValueView::Sub(left_data) if left_params.is_empty() => {
                        let (uses_positional, _) =
                            crate::method_signature_shared::auto_signature_uses(&left_data.body);
                        !uses_positional
                    }
                    _ => !left_variadic && left_params.len() == 1,
                };
                let left_args = crate::runtime::resolution_eval::composed_result_to_args(right_result, left_expects_single);
                return self.call_sub_value(left, left_args);
            }
            // The compiled bodies below merge the primers themselves.
            self.dispatch.set_pending_call_arg_sources_shared(own_sources);
            // Reject arguments for blocks with explicitly empty signatures
            // (e.g. `-> { ... }` which takes 0 parameters).
            if data.empty_sig && !call_args.is_empty() {
                return Err(Self::reject_args_for_empty_sig(&call_args));
            }
            // A code object built from a registry routine carries that routine's
            // compiled body (ADR-0019 C6c); run it as bytecode instead of
            // executing the AST copy the declaration left in `data.body`
            // (ADR-0019 C6d-4). This is the same fork `vm_call_on_value` takes
            // for the non-wrap dispatch of these code objects — the leg that
            // lands here is the wrap chain's direct-run of the original sub
            // (and the other carriers that call a routine value through the
            // interpreter entry). Blocks and closures keep the carrier below:
            // they carry `compiled_code`, never `compiled_routine`.
            //
            // Scalar `is rw`/`is raw` routines run compiled too: the binder
            // aliases such a param to a shared `ContainerRef` cell chained to
            // the caller's variable, so the wrap-chain relay no longer depends
            // on the carrier's same-name env merge (the gate that used to sit
            // here; see news/2026-08/rw-params-bind-shared-cells.md).
            if data.compiled_routine.is_some()
                && let Some(cf) = data.compiled_routine.clone()
            {
                // Prefer the routine's own nested-sub table over an empty one
                // (ADR-0019 C6e-3c): e.g. `_is-eqv`'s multi dispatch calling
                // `test-eqv`, a `sub` nested in its own body, needs this to
                // resolve `test-eqv`'s compiled routine key.
                let empty_fns = CompiledFns::default();
                let fns = cf.compiled_fns.as_deref().unwrap_or(&empty_fns);
                // Carrier parity: a binding failure here must surface raw
                // (X::TypeCheck::Binding), not reclassified as a compile-time
                // X::TypeCheck::Argument. One-shot; consumed at the callee's
                // entry — see suppress_binding_error_enhance.
                self.dispatch.suppress_binding_error_enhance = true;
                self.dispatch.value_call_bare_args = bare;
                return self.call_compiled_closure(&data, &cf.code, sanitized_args, fns);
            }
            // A `supply` block body keeps the carrier below, which hands it its
            // emitter and the panic->quit boundary (see `call_supply_callback`).
            if let Some(cc) = data.compiled_code.clone() {
                let empty_fns = CompiledFns::default();
                let fns = data.compiled_fns.as_deref().unwrap_or(&empty_fns);
                self.dispatch.value_call_bare_args = bare;
                return self.call_compiled_closure(&data, &cc, sanitized_args, fns);
            }
            // Every code object carries compiled bytecode: a routine its
            // `compiled_routine`, a block or closure its `compiled_code`
            // (ADR-0055 §8.3, #14572). One without either has no body to run.
            // A code object that carries only its AST body (an `our method`'s
            // sub form taken as `&Pkg::name`) compiles it once, as
            // `vm_call_on_value` does for the same value: a NativeCall
            // callback reaches it through here (Cairo's PNG stream writer).
            if !data.body.is_empty() {
                let (cc, own_fns) = self.caches.value_call_compiled_body(&data);
                self.dispatch.suppress_binding_error_enhance = true;
                self.dispatch.value_call_bare_args = bare;
                return self.call_compiled_closure(&data, &cc, sanitized_args, &own_fns);
            }
            return Err(RuntimeError::new(
                "Code object has no compiled body",
            ));
        }
        // A type coerces its argument, and any other value is called through
        // its `CALL-ME`, or lacks one.
        if matches!(func.view(), ValueView::Package(_)) {
            return self.vm_call_on_value(func, args, None);
        }
        self.try_compiled_method_or_interpret(func, "CALL-ME", args)
    }
}

// Cost: O(n) to scan, n = statements; the body is only copied when a
// phaser is split off.
/// Whether `stmt` is a block phaser [`crate::runtime::Interpreter::split_block_phasers`] takes
/// out of the body.
fn splits_off(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::Phaser {
            kind: PhaserKind::Pre
                | PhaserKind::Enter
                | PhaserKind::Post
                | PhaserKind::Leave
                | PhaserKind::Keep
                | PhaserKind::Undo,
            ..
        }
    )
}

/// Lift the exit phasers (`LEAVE`/`KEEP`/`UNDO`) of a variable's `will`
/// traits out of their [`Stmt::WillGroup`] so
/// [`crate::runtime::Interpreter::split_block_phasers`] runs them with the unit's other exit
/// phasers. They go to the FRONT of the list, in source order: the split
/// queues phasers from the back, so the front ones run last and the
/// traits run after every `LEAVE { }` block, each group last declared
/// first (measured against rakudo 2026.09, which runs all the blocks
/// first, then the variables' traits). The declaration itself stays where
/// it was. A list with no such block comes back unchanged.
// Cost: O(n), n = top-level statements plus those of each such block.
pub(super) fn lift_will_exit_phasers(stmts: Vec<Stmt>) -> Vec<Stmt> {
    let holds_exit = |stmt: &Stmt| {
        matches!(stmt, Stmt::WillGroup(inner) if crate::ast::var_will::has_exit(inner))
    };
    if !stmts.iter().any(holds_exit) {
        return stmts;
    }
    let mut lifted = Vec::new();
    let mut out = Vec::with_capacity(stmts.len());
    for stmt in stmts {
        match stmt {
            Stmt::WillGroup(inner) if crate::ast::var_will::has_exit(&inner) => {
                let (exits, rest) = crate::ast::var_will::partition_exits(inner);
                lifted.extend(exits);
                out.push(Stmt::WillGroup(rest));
            }
            other => out.push(other),
        }
    }
    lifted.extend(out);
    lifted
}

/// Whether [`crate::runtime::Interpreter::split_block_phasers`] would split anything off `stmts`.
// Cost: O(n), n = top-level statements.
pub(super) fn block_has_split_phasers(stmts: &[Stmt]) -> bool {
    stmts.iter().any(splits_off)
}

/// Move the bare top-level declarations (`our @log;`, `my $x;`, no
/// initializer) out of `body`, in source order, so they can run ahead of the
/// block's ENTER phasers. rakudo makes a variable when the unit is compiled,
/// so an ENTER sees the same container the later declaration gives the body.
// Cost: O(n), n = top-level statements.
pub(crate) fn take_bare_decls(body: &mut Vec<Stmt>) -> Vec<Stmt> {
    let is_bare = |stmt: &Stmt| {
        crate::compiler::Compiler::is_enter_hoistable_decl(stmt) || matches!(
            stmt,
            Stmt::VarDecl { is_our: true, expr, has_initializer: false, .. }
                if crate::compiler::Compiler::is_synthesized_decl_default(expr)
        )
    };
    if !body.iter().any(is_bare) {
        return Vec::new();
    }
    let (decls, rest) = std::mem::take(body).into_iter().partition(is_bare);
    *body = rest;
    decls
}

/// Unwrap a phaser statement as `split_block_phasers` hands it back: the
/// body to evaluate, plus a `PRE`/`POST` phaser's verbatim condition source
/// text (the empty string when there is none — an old AST, or a body that
/// arrived as a bare `Stmt::Block`).
pub(super) fn phaser_body_and_condition(stmt: &Stmt) -> (&[Stmt], &str) {
    match stmt {
        Stmt::Phaser {
            body, condition, ..
        } => (
            body,
            condition.as_ref().map(Symbol::as_str).unwrap_or_default(),
        ),
        Stmt::Block(body) => (body, ""),
        other => (std::slice::from_ref(other), ""),
    }
}

/// A definition standing for a captured candidate, for ranking it against the
/// core candidate set: a family a `sub EXPORT` hook handed out
/// (`Map.new(M::EXPORT::DEFAULT.WHO.pairs)`) holds the candidates as values,
/// and only their signature takes part in the ranking.
// Cost: O(p), p = the candidate's parameters.
fn definition_of_captured_candidate(data: &crate::value::SubData) -> Arc<FunctionDef> {
    Arc::new(FunctionDef {
        is_cached: false,
        package: data.package,
        name: data.name,
        params: data.params.clone(),
        param_defs: data.param_defs.clone(),
        body: Vec::new(),
        is_test_assertion: false,
        is_hidden_from_backtrace: false,
        is_rw: data.is_rw,
        is_raw: data.is_raw,
        declarator: crate::ast::RoutineDeclarator::Sub,
        empty_sig: false,
        is_stub: false,
        return_type: None,
        is_default: false,
        deprecated_message: None,
        op_prec: None,
        source_file: None,
        source_line: None,
        decl_order: 0,
        scope_depth: 0,
        is_multi_rule: false,
        parse_order: None,
        compiled: Default::default(),
        dispatchee_host: Default::default(),
        body_fp_cache: std::sync::OnceLock::new(),
        captured_readonly_host: Default::default(),
        body_facts_cache: std::sync::OnceLock::new(),
        composed_role: None,
        routine_host: Default::default(),
    })
}

/// Whether `captured`, a dispatcher's candidate list, is exactly `live`, the
/// family's current one, candidate by candidate ([`is_same_candidate`]).
// Cost: O(c), c = candidates.
fn captured_match_live(live: &[Arc<FunctionDef>], captured: &[Value]) -> bool {
    live.len() == captured.len()
        && live
            .iter()
            .zip(captured)
            .all(|(live, captured)| is_same_candidate(captured, live))
}

/// Whether the captured candidate code value is the live candidate `live`:
/// same package and name, and the same body when both are compiled.
// Cost: O(1).
pub(super) fn is_same_candidate(captured: &Value, live: &FunctionDef) -> bool {
    matches!(
        captured.view(),
        ValueView::Sub(data)
            if data.package == live.package
                && data.name == live.name
                && match (&data.compiled_routine, live.compiled_fn()) {
                    (Some(c), Some(l)) => c.fingerprint == l.fingerprint,
                    _ => true,
                }
    )
}

impl crate::runtime::resolution_caches::ResolutionCaches {
    /// A captured candidate's env is a clone of the one live when `&name` was
    /// evaluated, so it has no `&name`: a by-name call in its body (`b($n-1)`)
    /// cannot reach its own family once the declaring scope is gone. Bind the
    /// dispatcher being called under `&name` for this call (the Subs are
    /// immutable once built, so a standing back-reference is not an option).
    // Cost: O(e), e = size of the candidate's captured env (only when it lacks `&name`).
    // Cost: O(1) for a pair bound before; else O(e) to copy the candidate,
    // e = its env entries.
    pub(super) fn bind_family_dispatcher(
        &mut self,
        candidate: &Value,
        family: Option<&str>,
        dispatcher: &Value,
    ) -> Value {
        let (Some(family), ValueView::Sub(cand)) = (family, candidate.view()) else {
            return candidate.clone();
        };
        let key = match dispatcher.view() {
            ValueView::Sub(disp) => Some((
                crate::gc::Gc::as_ptr(&cand) as usize,
                crate::gc::Gc::as_ptr(&disp) as usize,
            )),
            _ => None,
        };
        if let Some(key) = key
            && let Some((_, _, bound)) = self.bound_family_dispatchers.get(&key)
        {
            return bound.clone();
        }
        let amp = format!("&{family}");
        if cand.env.contains_key(&amp) {
            return candidate.clone();
        }
        let mut next: crate::value::SubData = (**cand).clone();
        next.env.insert(amp, dispatcher.clone());
        let bound = Value::sub_value(crate::gc::Gc::new(next));
        if let Some(key) = key {
            // Bounded: a program that keeps minting operator scopes starts over.
            if self.bound_family_dispatchers.len() >= 256 {
                self.bound_family_dispatchers.clear();
            }
            self.bound_family_dispatchers.insert(
                key,
                (candidate.clone(), dispatcher.clone(), bound.clone()),
            );
        }
        bound
    }
}
