//! Frame-lexical routines at run time (ADR-0113).
//!
//! The compiler marks a `my sub` that its enclosing routine body only ever
//! calls by bare name (`compiler/frame_lexical_routines.rs`). Such a routine
//! never enters the program-global registry:
//!
//! - its declaration derives the routine's definition the first time it runs
//!   in an interpreter (through the ordinary registration, which is then
//!   rolled back) and is a single table probe after that;
//! - a call site lists it in its chunk's `lexical_routines`, and the call
//!   handlers hand it here before any name-keyed resolution runs.

use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::opcode::FrameLexicalRef;
use crate::value::FunctionDefHostExt;

/// What a frame-lexical call dispatches to: the routine's compiled body as
/// registration would have adapted it, and the package it runs in.
#[derive(Debug, Clone)]
pub(crate) struct FrameLexicalTarget {
    pub(crate) cf: Arc<CompiledFunction>,
    pub(crate) package: Symbol,
    pub(crate) name: Symbol,
    /// The definition registration derived, from which `&name` builds the
    /// routine's code object.
    pub(crate) def: Option<Arc<crate::ast::FunctionDef>>,
}

/// `Interpreter::frame_lexical_closure_bodies`: a closure body's shared
/// statement buffer address -> (that body, kept alive; its compiled chunk).
pub(crate) type FrameLexicalClosureBodies =
    rustc_hash::FxHashMap<usize, (Arc<Vec<crate::ast::Stmt>>, Arc<CompiledCode>)>;

/// A call site's argument-shape facts, as its opcode states them.
#[derive(Debug, Clone, Copy)]
pub(super) struct FrameLexicalCallSite {
    pub(super) arity: u32,
    pub(super) arg_sources_idx: Option<u32>,
    /// Whether the call site tracks rw-argument sources (a TRIR site's
    /// fallback call does not).
    pub(super) track_sources: bool,
    pub(super) call_has_named: bool,
}

/// Frame-lexical derivations shared by every interpreter of the process.
///
/// A derivation is a function of its [`FrameLexicalRef`] -- the routine's
/// name, the package its body was compiled under and the body's fingerprint,
/// all compile-time facts -- so one interpreter's result serves every other.
/// Without this table each spawned interpreter re-derived the routine on its
/// first declaration: the whole registration path, a registry snapshot and
/// rollback (which deep-copies the copy-on-write registry the task shares
/// with its parent), and a copy of the per-interpreter table. A `my sub`
/// declared inside a method that a `$*SCHEDULER.cue`d task calls paid that
/// once per task (ParaSeq's `BlockMapper.run`, #17337).
///
/// The per-interpreter `LexicalState::frame_lexical_routines` stays the
/// first level, so a declaration that already ran in this interpreter never
/// touches the lock; this table is read only on that table's miss.
type SharedDerivations = rustc_hash::FxHashMap<FrameLexicalRef, FrameLexicalTarget>;

fn shared_derivations() -> &'static std::sync::RwLock<SharedDerivations> {
    static TABLE: std::sync::OnceLock<std::sync::RwLock<SharedDerivations>> =
        std::sync::OnceLock::new();
    TABLE.get_or_init(Default::default)
}

/// The derivation another interpreter published for `r`.
// Cost: O(1) expected, one read-lock acquisition and a hash probe.
fn shared_derivation(r: FrameLexicalRef) -> Option<FrameLexicalTarget> {
    shared_derivations()
        .read()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .get(&r)
        .cloned()
}

/// Publish this interpreter's derivation for `r`. The first one wins: two
/// interpreters that race on the same key derived the same definition.
// Cost: O(1) expected, one write-lock acquisition and a hash insert.
fn publish_derivation(r: FrameLexicalRef, target: &FrameLexicalTarget) {
    shared_derivations()
        .write()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .entry(r)
        .or_insert_with(|| target.clone());
}

impl Interpreter {
    /// `RegisterDecl` of a frame-lexical sub plan: derive the definition once
    /// per process, register nothing.
    pub(super) fn exec_declare_frame_lexical_routine(
        &mut self,
        code: &CompiledCode,
        plan_idx: u32,
        r: FrameLexicalRef,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let plan_value = code
            .sub_decl_plans
            .get(plan_idx as usize)
            .is_some_and(|plan| plan.frame_lexical_value);
        // The scope's entry made this activation's clone.
        let entered = code
            .sub_decl_plans
            .get(plan_idx as usize)
            .is_some_and(|plan| plan.pass.entered);
        if entered && self.lexicals.frame_lexical_routines.contains_key(&r) {
            return Ok(());
        }
        if let Some(target) = self.lexicals.frame_lexical_routines.get(&r) {
            // Each entry of the scope makes a new clone of the routine
            // (rakudo): a run-time wrap of the previous entry's clone, made
            // or still to be made through a `&name` value of it, stays on
            // it, and this entry starts from a cell of its own (ADR-20889
            // W1, #20889). The site's prototype chain is adopted again.
            if let Some(def) = target.def.as_ref()
                && def.routine_cell().clone_needs_own_cell()
            {
                let mut fresh = (**def).clone();
                fresh.set_routine_cell(self.dispatch.fresh_clone_cell(def.routine_cell()));
                let mut target = target.clone();
                target.def = Some(std::sync::Arc::new(fresh));
                crate::runtime::cow_table_mut(&mut self.lexicals.frame_lexical_routines)
                    .insert(r, target);
            }
            let target = &self.lexicals.frame_lexical_routines[&r];
            if plan_value {
                let package = target.package;
                self.mint_callable_id(crate::meta_ns::MetaNs::CallableId.key_pair(package, r.name));
            }
            return Ok(());
        }
        // Another interpreter of this process derived it already (a sibling
        // task, or the parent after this thread was forked): adopt that
        // derivation, exactly as if the parent had derived it before the
        // fork.
        if let Some(target) = shared_derivation(r) {
            let package = target.package;
            crate::runtime::cow_table_mut(&mut self.lexicals.frame_lexical_routines)
                .insert(r, target);
            if plan_value {
                self.mint_callable_id(crate::meta_ns::MetaNs::CallableId.key_pair(package, r.name));
            }
            return Ok(());
        }
        // The ordinary registration performs every check and derivation a
        // declaration owes (signature normalization, type-constraint
        // resolution against the declaring package, redeclaration); keep
        // its definition and roll the registry back to what it was.
        let snapshot = self.snapshot_routine_registry();
        let registered = self.exec_register_sub_op_in_registry(code, plan_idx, compiled_fns);
        let def = registered.map(|()| {
            let key = crate::qualified::qualified(self.current_package_sym(), r.name);
            self.types.routines().functions.get(&key).cloned()
        });
        self.restore_routine_registry(snapshot);
        let def = def?;
        let key = code
            .sub_decl_plans
            .get(plan_idx as usize)
            .and_then(|plan| plan.compiled_routine_keys.first().copied());
        let cf = def
            .as_ref()
            .and_then(|def| def.compiled_fn().cloned())
            .or_else(|| key.and_then(|k| compiled_fns.get(&k).cloned()));
        let Some(cf) = cf else {
            return Err(RuntimeError::new(format!(
                "internal error: frame-lexical routine '{}' has no compiled body",
                r.name.as_str()
            )));
        };
        let package = def
            .as_ref()
            .map_or_else(|| self.current_package_sym(), |def| def.package);
        let target = FrameLexicalTarget {
            cf,
            package,
            name: r.name,
            def,
        };
        // Only a derivation whose package came from the definition itself is
        // a function of the key alone; the fallback reads this interpreter's
        // current package.
        if target.def.is_some() {
            publish_derivation(r, &target);
        }
        crate::runtime::cow_table_mut(&mut self.lexicals.frame_lexical_routines).insert(r, target);
        if plan_value {
            self.mint_callable_id(crate::meta_ns::MetaNs::CallableId.key_pair(package, r.name));
        }
        Ok(())
    }

    /// Give this activation of a frame-lexical routine used as a value its
    /// own callable identity, as a registration would: every `&name` read
    /// until the declaration runs again denotes the same routine object.
    // Cost: O(1) expected.
    fn mint_callable_id(&mut self, key: Symbol) -> i64 {
        let id = crate::value::next_instance_id() as i64;
        self.env_mut().insert_sym_noting(key, Value::int(id));
        id
    }

    /// The callable id that names the running frame of `cf`, whose marker is
    /// `key` (`called_routine_id_key`): the one its registration made, else, when the body creates
    /// closures, a new one for this activation. A frame-lexical routine has no
    /// registration, and a `return` in a block it creates would otherwise carry
    /// the id of the routine around it and leave that one. 0 for neither.
    // Cost: O(1) expected.
    pub(super) fn frame_callable_id(&mut self, cf: &CompiledFunction, key: Symbol) -> i64 {
        match self.registration_callable_id(key) {
            Some(id) => id,
            None if cf.code.closure_compiled_codes.is_empty() => 0,
            None => self.mint_callable_id(key),
        }
    }

    /// `&name` for a frame-lexical routine this chunk lists: the routine's
    /// code object, capturing the environment at the point of use (where
    /// every enclosing lexical the routine reads is already declared).
    /// `None` when this interpreter has not derived the routine yet.
    pub(super) fn frame_lexical_code_object(
        &self,
        code: &CompiledCode,
        name: Symbol,
    ) -> Option<Value> {
        self.frame_lexical_value(code.lexical_routine(name)?)
    }

    /// The code object of the frame-lexical routine `r`; `None` when this
    /// interpreter has not derived the routine yet.
    // Cost: O(1) expected plus one `FunctionDef` clone.
    pub(super) fn frame_lexical_value(&self, r: FrameLexicalRef) -> Option<Value> {
        let def = self.lexicals.frame_lexical_routines.get(&r)?.def.as_ref()?;
        Some(self.sub_value_from_function_def((**def).clone()))
    }

    /// The definition a bare call to `name` in this chunk dispatches to when
    /// that call is a frame-lexical one: the chunk lists `name`, this
    /// interpreter has derived the routine, and no `.wrap` diverts the call
    /// to by-name dispatch — exactly the cases
    /// [`Interpreter::exec_frame_lexical_call`] does not decline. `None`
    /// otherwise, so a caller falls back to the name-keyed question.
    // Cost: O(l), l = frame-lexical routines this chunk calls (a short list).
    pub(super) fn frame_lexical_call_def(
        &self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<&Arc<crate::ast::FunctionDef>> {
        let r = code.lexical_routine_at(name_idx)?;
        let def = self.lexicals.frame_lexical_routines.get(&r)?.def.as_ref()?;
        // A wrapped routine runs its chain (ADR-20889 W1).
        if self.dispatch.any_routine_wrapped() && def.routine_cell().has_wrappers() {
            return None;
        }
        Some(def)
    }

    /// The cold path of a `CallTrir` site whose callee is a frame-lexical
    /// routine (ADR-0113). Such a routine is never registered, so the
    /// by-name fallback cannot find it; the call goes through the lexical
    /// table the site's chunk carries instead. `None` when the callee is
    /// not one of this chunk's frame lexicals, or has not been derived.
    pub(super) fn exec_call_trir_fallback_frame_lexical(
        &mut self,
        code: &CompiledCode,
        site: &crate::trir::TrCallSite,
        compiled_fns: &CompiledFns,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(r) = code
            .lexical_routines
            .iter()
            .copied()
            .find(|r| r.name == site.name)
        else {
            return Ok(None);
        };
        if !self.lexicals.frame_lexical_routines.contains_key(&r) {
            return Ok(None);
        }
        let args = self.trir_site_fallback_args(site, code);
        let arity = args.len() as u32;
        let base = self.stack.len();
        self.stack.extend(args);
        let call = FrameLexicalCallSite {
            arity,
            arg_sources_idx: None,
            track_sources: false,
            call_has_named: false,
        };
        let out = self.exec_frame_lexical_call(
            code,
            r,
            call,
            compiled_fns,
            &crate::runtime::call_site::CallSite::none(),
        )?;
        if out.is_none() {
            // Declined with the arguments untouched: take them back, so the
            // by-name fallback starts from the stack it expects.
            self.stack.truncate(base);
        }
        Ok(out)
    }

    /// A bare call site whose callee this chunk lists as a frame-lexical
    /// routine. Pops the `arity` arguments and returns the call's value, or
    /// `None` (arguments untouched) when this interpreter has not derived the
    /// routine, so the caller's ordinary dispatch takes over.
    pub(super) fn exec_frame_lexical_call(
        &mut self,
        code: &CompiledCode,
        r: FrameLexicalRef,
        site: FrameLexicalCallSite,
        compiled_fns: &CompiledFns,
        call_site: &crate::runtime::call_site::CallSite,
    ) -> Result<Option<Value>, RuntimeError> {
        let target = self.lexicals.frame_lexical_routines.get(&r).cloned();
        let family = match target {
            Some(_) => None,
            None => self.lexical_family(r),
        };
        if target.is_none() && family.is_none() {
            return Ok(None);
        }
        let FrameLexicalCallSite {
            arity,
            arg_sources_idx,
            track_sources,
            call_has_named,
        } = site;
        let arity = arity as usize;
        if self.stack.len() < arity {
            return Err(RuntimeError::new("Interpreter stack underflow in CallFunc"));
        }
        let start = self.stack.len() - arity;
        // A family's call can turn out to go by name, from the same stack.
        let raw_args: Vec<Value> = match &family {
            Some(_) => self.stack[start..].to_vec(),
            None => self.stack.drain(start..).collect(),
        };
        let decoded_sources = if track_sources {
            self.decode_arg_sources(code, arg_sources_idx)
        } else {
            None
        };
        let (args, arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax(
            code,
            raw_args,
            arg_sources_idx,
            decoded_sources,
        );
        let (args, callsite_line) = self.sanitize_call_args_owned(args);
        let arg_sources = arg_sources.filter(|s| s.len() == args.len());
        // `CallFuncNamed` counts the parser's callsite-line marker among its
        // named arguments; once that is stripped a call may have none left.
        let call_has_named = call_has_named
            && args
                .iter()
                .any(|a| matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)));
        let args = if self.in_lvalue_assignment {
            args
        } else if family.is_some() {
            // The candidates' types say whether a Proxy is fetched.
            args
        } else if let Some(def) = target.as_ref().and_then(|target| target.def.as_ref()) {
            self.auto_fetch_proxy_args_for_params(&def.param_defs, args)?
        } else {
            self.auto_fetch_proxy_args(args)?
        };
        self.set_pending_callsite_line(callsite_line);
        let call_site = crate::runtime::call_site::CallSite {
            arg_kinds: crate::vm::CallArgKinds {
                named: call_has_named,
                ..call_site.arg_kinds
            },
            ..call_site.clone()
        };
        let result = match (&target, &family) {
            (Some(target), _) => self
                .call_frame_lexical_target(
                    Some(code),
                    target,
                    args,
                    arg_sources,
                    compiled_fns,
                    &call_site,
                )
                .map(Some),
            (None, Some(family)) => self.call_lexical_family(
                Some(code),
                (r, family),
                &args,
                arg_sources,
                compiled_fns,
                &call_site,
            ),
            (None, None) => Ok(None),
        };
        if family.is_some() && !matches!(result, Ok(None)) {
            self.stack.truncate(start);
        }
        // Captured-outer and `is rw` writes the callee recorded reach the
        // caller's slots on either exit, as for any compiled call.
        self.apply_pending_rw_writeback(code);
        result
    }

    /// Call `target` with `args`. `code` is the calling chunk, which the
    /// positional light bind reads for rw-argument sources; a call out of a
    /// TRIR body has none.
    pub(crate) fn call_frame_lexical_target(
        &mut self,
        code: Option<&CompiledCode>,
        target: &FrameLexicalTarget,
        args: Vec<Value>,
        arg_sources: Option<Vec<Option<String>>>,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        let call_has_named = site.arg_kinds.named;
        // The declaring activation a TRIR caller handed over is for the TRIR
        // door below alone: taken now, so no other code that runs first (a
        // wrap chain, an autothreaded call) can inherit it.
        let inherited_activation = self.trir.pending_activation.take();
        // A wrapped routine runs its wrap chain, which lives on the routine
        // itself (ADR-20889 W1).
        if self.dispatch.any_routine_wrapped()
            && let Some(def) = target.def.as_ref()
            && def.routine_cell().has_wrappers()
        {
            let routine = self.sub_value_from_function_def((**def).clone());
            return self.call_sub_value(routine, args);
        }
        let cf = &target.cf;
        let name_sym = target.name;
        let name = name_sym.as_str();
        // The caller may be a closure whose table lacks the nested subs this
        // routine declares (`$lock.protect: { parse(...) }`): the routine's
        // body resolves its own `RegisterDecl`s from its own table.
        let compiled_fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
        // Junction autothreading: the same rule as `maybe_autothread_func_call`,
        // against the routine's own signature rather than one resolved by name.
        if let Some(threaded) =
            self.thread_over_junction(&cf.param_defs, &args, &mut |me, args, at| {
                // An eigenstate is a value, not the variable holding the Junction.
                let mut sources = arg_sources.clone();
                if let Some(source) = sources.as_mut().and_then(|s| s.get_mut(at)) {
                    *source = None;
                }
                me.call_frame_lexical_target(code, target, args, sources, compiled_fns, site)
            })?
        {
            return Ok(threaded);
        }
        // The routine's TRIR chunk, under the admissions the by-name door
        // applies (`exec_call_func_op`'s resolution-cache hit). Its free
        // variables are seeded as for any routine-nested sub: by the
        // declaration's hidden aliases, which the caller's env holds because
        // a frame-lexical routine is only ever called from inside the
        // routine that declares it (`trir_declared_binding`).
        if !call_has_named
            && cf.trir.is_some()
            && let Some(result) = {
                self.trir.pending_activation = inherited_activation;
                let r = self.try_call_trir_values(cf, &args, code, compiled_fns, true);
                self.trir.pending_activation = None;
                r
            }
        {
            return self.maybe_fetch_rw_proxy(result?, cf.fetches_returned_proxy());
        }
        let result = if args.is_empty()
            && !cf.is_raw
            && crate::vm::vm_call_eligibility::is_fast_call_eligible(cf, name)
        {
            self.call_compiled_function_fast(cf, name, name_sym, compiled_fns)?
        } else if !call_has_named
            && self.is_positional_light_call_eligible_where(
                cf,
                name,
                Self::positional_light_argc(&args),
                &args,
                code,
                if site.skip_constraint_recheck {
                    crate::vm::LightBindTrust::Wheres
                } else {
                    crate::vm::LightBindTrust::None
                },
            )
        {
            if site.skip_constraint_recheck {
                let result = self.call_compiled_function_positional_light_wheres_run(
                    cf,
                    &args,
                    compiled_fns,
                    (name, name_sym),
                    code,
                    site,
                )?;
                return self.maybe_fetch_rw_proxy(result, cf.fetches_returned_proxy());
            }
            self.call_compiled_function_positional_light(
                cf,
                &args,
                compiled_fns,
                (name, name_sym),
                code,
                site,
            )?
        } else if crate::vm::vm_call_eligibility::is_light_call_eligible(
            cf,
            name,
            crate::vm::LightBindTrust::None,
        ) && !self.named_light_call_needs_binder(cf, &args, arg_sources.as_deref(), code)
        {
            let mut args = args;
            self.bind_named_term_args(cf, &mut args, None, code);
            self.call_compiled_function_light(cf, &args, compiled_fns, name, name_sym, site)?
        } else {
            self.dispatch.discard_pending_call_arg_sources();
            let result = self.call_compiled_function_named(
                cf,
                args,
                compiled_fns,
                target.package,
                name_sym,
                &site.with_arg_sources(arg_sources.map(crate::opcode::ArgSourceNames::shared)),
            );
            self.dispatch.set_pending_call_arg_sources(None);
            result?
        };
        self.maybe_fetch_rw_proxy(result, cf.fetches_returned_proxy())
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// A closure is being created from `code.stmt_pool[idx]` with the compiled
    /// chunk `cc`. When that chunk calls a frame-lexical routine, remember the
    /// body so a carrier recompile of it inherits the call table (see
    /// [`crate::runtime::lexical_state::LexicalState::inherit_frame_lexical_for_body`]).
    #[inline]
    pub(super) fn note_frame_lexical_closure_body(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        cc: &Option<Arc<CompiledCode>>,
    ) {
        let Some(cc) = cc else { return };
        if !cc.lexical_subtree {
            return;
        }
        let body = code.closure_body_arc(idx as usize);
        if body.is_empty() {
            return;
        }
        let key = body.as_ptr() as usize;
        if !self.frame_lexical_closure_bodies.contains_key(&key) {
            crate::runtime::cow_table_mut(&mut self.frame_lexical_closure_bodies)
                .insert(key, (body, Arc::clone(cc)));
        }
    }

    /// A carrier path compiled `body` afresh from its AST. When `body` is a
    /// closure body whose own chunk calls frame-lexical routines, give the
    /// fresh chunk the same call table.
    pub(crate) fn inherit_frame_lexical_for_body(
        &self,
        body: &[crate::ast::Stmt],
        code: &mut CompiledCode,
        fns: &mut CompiledFns,
    ) {
        if self.frame_lexical_closure_bodies.is_empty() || body.is_empty() {
            return;
        }
        if let Some((_, origin)) = self
            .frame_lexical_closure_bodies
            .get(&(body.as_ptr() as usize))
        {
            crate::compiler::frame_lexical_inherit::inherit_frame_lexical_routines(
                code, fns, origin,
            );
        }
    }
}
