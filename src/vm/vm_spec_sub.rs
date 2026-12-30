//! Subs and `multi` candidates in the specializing tier (ADR-23196 C1).
//!
//! The positional light bind (`vm_call_light`) asks [`Interpreter::try_sub_spec`]
//! once it knows which routine runs and before it builds a frame. A routine
//! whose type feedback has settled is compiled once, as a method's body is
//! (`SpecBody::compile`), for a [`SpecTarget`] with no receiver. A run that
//! bails left the arguments where they were, and the light frame runs the
//! call; a run that stops hands that frame the state to continue from
//! (`SpecResume`).
//!
//! The compiled routine is cached per interpreter under the address of its
//! code, which the entry keeps alive, and under the registry write
//! generation: a declaration, a later `multi` candidate or a wrap retires it.
//! The entry is not a plan per call site, as a method's is: resolution has
//! already picked the routine, so there is nothing about the site to record.

use super::vm_spec_body::{MAX_SPEC_BAIL_STREAK, SpecCell};
use super::vm_spec_exec::{RunEnd, SpecRun};
use super::vm_spec_run::{SpecResume, SpecStores};
use super::vm_spec_target::SpecTarget;
use super::*;
use crate::ast::ParamDef;
use crate::runtime::MethodDef;
use std::sync::atomic::Ordering::Relaxed;

/// One routine's entry in `ResolutionCaches::spec_subs`.
#[derive(Debug)]
pub(crate) struct SubSpec {
    /// Keeps the code alive, so its address names no other routine.
    _code: Arc<CompiledCode>,
    /// `None`: the routine's shape is outside the tier.
    entry: Option<SubEntry>,
}

#[derive(Debug)]
pub(super) struct SubEntry {
    /// The routine's signature in the form the tier reads (`SpecTarget`).
    def: MethodDef,
    package: Symbol,
    /// The code is a closure's (`vm_spec_closure`).
    closure: bool,
    pub(super) cell: SpecCell,
    pub(super) atomic_names: crate::local_read_names::NameMask,
    /// Per parameter: its default is computed before the body starts
    /// (`vm_spec_sub_default`).
    pub(super) arithmetic_defaults: Box<[bool]>,
}

impl SubSpec {
    // Cost: O(1).
    pub(super) fn entry(&self) -> Option<&SubEntry> {
        self.entry.as_ref()
    }
}

impl SubEntry {
    /// The body was tried and is outside the tier, or bailed too often.
    // Cost: O(1).
    pub(super) fn given_up(&self) -> bool {
        self.cell
            .get()
            .is_some_and(|body| body.is_none_or(|spec| spec.disabled.load(Relaxed)))
    }

    // Cost: O(1).
    pub(super) fn target(&self) -> SpecTarget<'_> {
        SpecTarget {
            def: &self.def,
            owner: self.package,
            receiver: false,
            closure: self.closure,
        }
    }

    /// The compiled body, when one was compiled.
    // Cost: O(1).
    pub(super) fn compiled_body(&self) -> Option<&super::vm_spec_body::SpecBody> {
        self.cell.get().flatten()
    }

    /// The body of code `cc` for the kinds of `args`, compiled now when it was
    /// not tried before; `None` when it is outside the tier, or there are
    /// bodies for too many other kinds.
    // Cost: O(p), p = parameters; O(n) the first time, n = body ops.
    pub(super) fn compiled(
        &self,
        cc: &CompiledCode,
        args: &[Value],
        name: Symbol,
    ) -> Option<&super::vm_spec_body::SpecBody> {
        self.cell
            .body_for(args, || self.compile_now(cc, args, name))
    }

    /// Compile code `cc` for `args`.
    // Cost: O(n), n = body ops.
    fn compile_now(
        &self,
        cc: &CompiledCode,
        args: &[Value],
        name: Symbol,
    ) -> Option<super::vm_spec_body::SpecBody> {
        let compiled = super::vm_spec_body::SpecBody::compile(self.target(), cc, cc, args);
        match &compiled {
            Some(body) => super::vm_spec_tier::record_specialization(body.guard_count()),
            None => {
                super::vm_spec_tier::record_declined();
                if super::vm_spec_tier::spec_tier_why() {
                    let kind = if self.closure { "closure" } else { "sub" };
                    eprintln!("[mutsu spec-tier] declined {kind} {name}");
                }
            }
        }
        compiled
    }
}

/// A `MethodDef` with nothing but a signature, for a target that is not a
/// method.
// Cost: O(1), its cells and names.
pub(super) fn tier_def(params: Arc<Vec<String>>, param_defs: Arc<Vec<ParamDef>>) -> MethodDef {
    MethodDef {
        value_prototype: None,
        syms: Default::default(),
        lexical_package: crate::sym!("GLOBAL"),
        lexical_import_chain: Default::default(),
        params,
        param_defs,
        body: Default::default(),
        is_rw: false,
        is_raw: false,
        is_private: false,
        is_multi: false,
        is_my: false,
        role_origin: None,
        original_role: None,
        return_type: None,
        compiled_code: None,
        compiled_fns: None,
        delegation: None,
        is_default: false,
        deprecated_message: None,
        is_submethod: false,
        is_hidden_from_backtrace: false,
        captured_env: None,
        capture_cell: None,
        source_file: None,
        role_param_bindings: None,
        nested_capture_index: None,
        captured_readonly: None,
        routine_cell: Default::default(),
        augment_epoch: 0,
    }
}

/// The signature of `cf` with the parameters `param_defs`, named `params`, as
/// the tier reads one.
// Cost: O(1), a few `Arc` clones and the return type's name.
pub(super) fn sub_def(
    cf: &CompiledFunction,
    params: Arc<Vec<String>>,
    param_defs: Arc<Vec<ParamDef>>,
) -> MethodDef {
    MethodDef {
        lexical_package: cf.package_sym(),
        return_type: cf.return_type.clone(),
        compiled_code: Some(cf.code.clone()),
        is_hidden_from_backtrace: cf.is_hidden_from_backtrace,
        source_file: cf.source_file.clone(),
        ..tier_def(params, param_defs)
    }
}

/// Whether `cf`, whose light frame names the routine on a root of its own
/// (`light_body_needs_own_frame`), does so only because its body calls a code
/// value. A compiled body creates no closure that would capture up to that
/// root, and it ends with whatever a callee throws, a `return` of an outer
/// routine included.
// Cost: O(1).
fn only_calls_code_values(cf: &CompiledFunction) -> bool {
    cf.inner_subs_are_closures && cf.code.closure_compiled_codes.is_empty()
}

impl Interpreter {
    /// Whether the feedback of `cf` has settled and the tier is on: its light
    /// calls try a specialized body.
    // Cost: O(1).
    #[inline]
    pub(super) fn sub_spec_settled(cf: &CompiledFunction) -> bool {
        #[cfg(feature = "jit")]
        let settled = cf.code.jit.spec.settled();
        #[cfg(not(feature = "jit"))]
        let settled = {
            let _ = cf;
            false
        };
        settled && super::vm_spec_tier::spec_tier_enabled()
    }

    /// The specialized run of the light call of `cf` on the arguments
    /// `stack[args_base..]`. `Some`: the call's result, its arguments
    /// consumed. `None`: the light frame runs the call on the arguments,
    /// which are still there, from the start or from `resume`.
    // Cost: O(n), n = body ops, plus the calls it makes; the first run after
    // the feedback settles adds the O(n) compile.
    #[inline]
    pub(super) fn try_sub_spec(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
        (compiled_fns, func_name_sym, value_only_result): (&CompiledFns, Symbol, bool),
        resume: &mut Option<Box<SpecResume>>,
    ) -> Option<Result<Value, RuntimeError>> {
        if !Self::sub_spec_settled(cf) {
            return None;
        }
        self.try_settled_sub_spec(
            cf,
            args_base,
            (compiled_fns, func_name_sym, value_only_result),
            resume,
        )
    }

    fn try_settled_sub_spec(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
        (compiled_fns, func_name_sym, value_only_result): (&CompiledFns, Symbol, bool),
        resume: &mut Option<Box<SpecResume>>,
    ) -> Option<Result<Value, RuntimeError>> {
        let sub = self.sub_spec_entry(cf);
        let entry = sub.entry.as_ref()?;
        let given = &self.stack[args_base..];
        // A routine with named parameters is the named light bind's
        // (`vm_spec_sub_named`).
        if given.len() != cf.param_defs.len() || cf.named_call_plan.is_some() || entry.given_up() {
            return None;
        }
        // Before the arguments are copied out.
        let kinds = given.iter().map(|arg| {
            crate::opcode::spec_profile::observed_kind(&super::vm_call_light::arg_binding_value(
                arg,
            ))
        });
        if let Some(None) = entry.cell.tried_for(kinds) {
            super::vm_spec_tier::record_tuple_miss();
            return None;
        }
        let args: Vec<Value> = given
            .iter()
            .map(|a| super::vm_call_light::arg_binding_value(a).into_owned())
            .collect();
        let done = self.run_sub_spec(
            cf,
            entry,
            &args,
            (compiled_fns, func_name_sym, value_only_result),
            resume,
        )?;
        self.stack.truncate(args_base);
        Some(done)
    }

    /// Run the compiled body of `cf` on `args`, one value a parameter in the
    /// order of `entry`'s signature. `None`: the frame runs the call, from the
    /// start or from `resume`.
    // Cost: O(p + n), p = parameters, n = body ops, plus the calls it makes;
    // the first run adds the O(n) compile.
    pub(super) fn run_sub_spec(
        &mut self,
        cf: &CompiledFunction,
        entry: &SubEntry,
        args: &[Value],
        (compiled_fns, func_name_sym, value_only_result): (&CompiledFns, Symbol, bool),
        resume: &mut Option<Box<SpecResume>>,
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.spec_process_gates_ok(&entry.atomic_names) {
            return None;
        }
        let spec = entry.compiled(&cf.code, args, func_name_sym)?;
        if !spec.args_proved.load(Relaxed) {
            if !self.lean_args_ok(
                &entry.def,
                super::vm_method_user_named::LeanArgTypes::Sub,
                args,
            ) {
                return None;
            }
            if spec.kinds_fix_arg_gate() && self.param_types_fix_arg_gate(&entry.def) {
                spec.args_proved.store(true, Relaxed);
            }
        }
        let run = SpecRun {
            held_back: false,
            spec,
            target: entry.target(),
            cc: &cf.code,
            body: &cf.code,
            fns: Some(compiled_fns),
            receiver: &Value::NIL,
            args,
            upvalues: &[],
            frame: None,
            light: None,
        };
        // The body stores into no attribute, so nothing is ever buffered.
        let mut stores = SpecStores::new();
        // A type name in the body means what it does in the routine's unit.
        let end = if spec.calls()
            || !spec.kind_memos.is_empty()
            || !spec.frees.is_empty()
            || spec.reads_package
        {
            self.run_sub_spec_framed(cf, func_name_sym, value_only_result, &run, &mut stores)
        } else {
            self.run_spec_body(&run, &mut stores)
        };
        let bailed = matches!(end, RunEnd::Bail);
        let done = match end {
            RunEnd::Value(v) => {
                super::vm_spec_tier::record_entry();
                Ok(v)
            }
            RunEnd::Err(e) => Err(e),
            RunEnd::Bail | RunEnd::Stop(_) => {
                // Only a bail counts toward giving up, as for a method.
                if bailed
                    && !super::vm_spec_tier::spec_stress()
                    && spec.bail_streak.fetch_add(1, Relaxed) + 1 >= MAX_SPEC_BAIL_STREAK
                {
                    spec.disabled.store(true, Relaxed);
                }
                super::vm_spec_tier::record_deopt(super::vm_spec_tier::DeoptReason::Unhandled);
                if let RunEnd::Stop(r) = end {
                    *resume = Some(r);
                }
                return None;
            }
        };
        spec.bail_streak.store(0, Relaxed);
        Some(done)
    }

    /// The routine's entry, made on the first ask under this registry write
    /// generation.
    // Cost: O(1), a hash probe; O(p + l) to make one, p = parameters,
    // l = locals.
    pub(super) fn sub_spec_entry(&mut self, cf: &CompiledFunction) -> Arc<SubSpec> {
        let generation = self.types.registry_write_generation();
        let key = Arc::as_ptr(&cf.code) as usize;
        if let Some(found) = self.caches.spec_subs.get(generation, &key) {
            return found.clone();
        }
        let def = match cf.named_call_plan.as_deref() {
            Some(plan) => super::vm_spec_sub_named::positional_twin_def(cf, plan),
            None => Some(sub_def(cf, cf.params.clone(), cf.param_defs.clone())),
        };
        let made = Arc::new(SubSpec {
            _code: cf.code.clone(),
            entry: def
                // A stopped run hands its slots to the light frame, over the
                // `state` variables that frame loaded.
                .filter(|def| {
                    cf.code.state_locals.is_empty() && self.sub_spec_shape_ok(cf, &def.param_defs)
                })
                .map(|def| SubEntry {
                    def,
                    package: cf.package_sym(),
                    closure: false,
                    cell: SpecCell::default(),
                    atomic_names: super::vm_method_slot_frame::slot_frame_atomic_names(&cf.code),
                    arithmetic_defaults: super::vm_spec_sub_default::arithmetic_defaults(cf),
                }),
        });
        self.caches.spec_subs.insert(generation, key, made.clone());
        made
    }

    /// The entry of closure code `cc`, whose leading `params` slots are its
    /// parameters.
    // Cost: O(1), a hash probe; O(p + l) to make one, p = parameters,
    // l = locals.
    pub(super) fn closure_spec_entry(
        &mut self,
        cc: &Arc<CompiledCode>,
        package: Symbol,
        params: usize,
    ) -> Arc<SubSpec> {
        let generation = self.types.registry_write_generation();
        let key = Arc::as_ptr(cc) as usize;
        if let Some(found) = self.caches.spec_subs.get(generation, &key) {
            return found.clone();
        }
        let made = Arc::new(SubSpec {
            _code: cc.clone(),
            entry: Some(SubEntry {
                def: super::vm_spec_closure::closure_def(cc, params),
                package,
                closure: true,
                cell: SpecCell::of_closure(),
                atomic_names: super::vm_method_slot_frame::slot_frame_atomic_names(cc),
                arithmetic_defaults: Box::default(),
            }),
        });
        self.caches.spec_subs.insert(generation, key, made.clone());
        made
    }

    /// The process gates a method's body asks (`try_planned_method_spec`).
    // Cost: O(1).
    #[inline]
    pub(super) fn spec_process_gates_ok(
        &self,
        atomic_names: &crate::local_read_names::NameMask,
    ) -> bool {
        !super::vm_jit::user_infix_declared()
            && !self.dispatch.compiled_bodies_miss_a_wrap()
            && !self.types.core_scalar_name_subset
            && self.slot_frame_entry_ok(atomic_names)
    }

    /// Whether the light frame of `cf` binds and leaves nothing a compiled
    /// body does not reproduce: parameters as a lean method frame binds them,
    /// (`param_defs`, the signature the tier reads), no container result, no inner routine to register, no attribute read.
    // Cost: O(p + l), p = parameters, l = locals.
    fn sub_spec_shape_ok(&self, cf: &CompiledFunction, param_defs: &[ParamDef]) -> bool {
        !cf.is_rw
            && !cf.is_raw
            && !cf.is_cached
            && !cf.uses_return_rw
            && !cf.keeps_returned_proxy
            && !cf.has_rw_positional_param
            && !cf.has_raw_positional_param
            && (!cf.has_inner_subs || only_calls_code_values(cf))
            && !cf.declares_inner_routines
            && cf.deprecated_info.is_none()
            && cf.code.is_routine
            && (0..cf.code.locals.len()).all(|i| cf.code.local_attr_key(i).is_none())
            && param_defs.iter().all(|pd| {
                crate::opcode::FastParamCheck::is_plain_code(pd)
                    || super::vm_method_lean_shapes::lean_param_ok_where(pd, false, true, false)
                        && !pd.slurpy
                        && !pd.is_invocant
                        && pd.type_constraint.as_deref().is_none_or(|tc| {
                            let class = tc.strip_suffix(":D").unwrap_or(tc);
                            class == "UInt"
                                || super::vm_method_lean_shapes::lean_type_ok(tc)
                                || self.types.is_lean_nominal_class(class)
                                || super::vm_method_lean_shapes::container_type(tc).is_some()
                        })
            })
    }

    /// Run a body that calls: under the routine's unit, package and pragma,
    /// with the routine frame its callees see, as the light frame does.
    // Cost: the body's.
    fn run_sub_spec_framed(
        &mut self,
        cf: &CompiledFunction,
        func_name_sym: Symbol,
        value_only_result: bool,
        run: &SpecRun<'_>,
        stores: &mut SpecStores,
    ) -> RunEnd {
        self.in_sub_frame(cf, func_name_sym, value_only_result, |vm| {
            if run.spec.frees.is_empty() {
                return vm.run_spec_body(run, stores);
            }
            let upvalues = vm.spec_free_bindings(run.body, &run.spec.frees);
            let run = SpecRun {
                upvalues: &upvalues,
                ..*run
            };
            vm.run_spec_body(&run, stores)
        })
    }

    /// `run` under the unit, package, pragma and routine frame of `cf`, all
    /// put back afterwards.
    // Cost: O(1) beyond `run`.
    pub(super) fn in_sub_frame<T>(
        &mut self,
        cf: &CompiledFunction,
        func_name_sym: Symbol,
        value_only_result: bool,
        run: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let saved_unit = self.enter_compilation_unit(cf);
        let saved_line = self.cur_source_line;
        let saved_package = self.enter_routine_package(cf);
        let saved_pragmas = self.save_pragma_state();
        self.module.lexical_fatal_mode = cf.captured_fatal_mode;
        let code = Arc::as_ptr(&cf.code) as usize;
        self.push_routine_with_visibility(
            cf.package_sym(),
            func_name_sym,
            self.current_source_line(),
            self.executing_source_file_sym(),
            cf.source_file_sym(),
            cf.is_hidden_from_backtrace,
            code,
            cf.code.outer_is_unit,
        );
        self.bind_lexsub_call_cells(code, func_name_sym, None);
        if value_only_result {
            self.mark_top_frame_value_only_result();
        }
        // As the light frame: a panic in the body restores the caller's
        // state before it unwinds to an enclosing `try`.
        let outcome = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| run(self)));
        self.pop_routine();
        self.restore_pragma_state(saved_pragmas);
        self.leave_routine_package(saved_package);
        self.cur_source_line = saved_line;
        self.current_unit = saved_unit;
        match outcome {
            Ok(end) => end,
            Err(payload) => std::panic::resume_unwind(payload),
        }
    }
}
