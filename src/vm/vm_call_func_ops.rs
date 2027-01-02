use super::vm_call_helpers::CallArgKinds;
use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::opcode::StaticArgTypes;
use crate::runtime::StaticCallSite;
use crate::runtime::call_site::CallSite;
use crate::runtime::dispatch_key;
use crate::runtime::native_increment_dispatch::IncrementOp;
use crate::symbol::Symbol;
use crate::value::FunctionDefHostExt;

/// What the site of a `CallOnCodeVar` says of its arguments (the op's fields
/// of these names).
#[derive(Clone, Copy)]
pub(super) struct CodeVarSite {
    pub(super) bare_args: bool,
    pub(super) static_arg_types: StaticArgTypes,
}

impl Default for CodeVarSite {
    fn default() -> Self {
        Self {
            bare_args: false,
            static_arg_types: StaticArgTypes::NONE,
        }
    }
}

/// Where [`Interpreter::exec_call_on_code_var_op`] finds the code object a
/// `&name(...)` call invokes.
pub(super) enum CodeVarBinding {
    /// Resolve `&name` by name from the running frame.
    ByName,
    /// The running frame's own `&name` slot, resolved by the compiler
    /// (`OpCode::CallOnCodeVar::local_slot`): a `&`-sigil parameter or
    /// `my &name` in scope at the call. Its binding is the callee, as
    /// `GetCodeVarLocal` reads it for `&name` as a value; an unset slot falls
    /// back to the by-name resolution.
    Local(u32),
    /// A closure's captured binding, by upvalue index
    /// (`OpCode::CallOnCodeVar::upvalue`).
    Upvalue(u32),
    /// Already resolved by the caller: a lexical import's code object
    /// (`OpCode::LexImportCall`, ADR-8751 stage 1).
    Bound(Value),
    /// The value of the running routine's `&name` parameter, where that
    /// routine has no frame of its own (`vm_spec_param_code`).
    Held(Value),
    /// A lexical import's routine definition, called as the registry alias
    /// it was found through would be (`OpCode::LexImportCall`).
    Routine(std::sync::Arc<crate::ast::FunctionDef>),
}

impl Interpreter {
    /// Record a name-keyed positional-light target, retiring every filled
    /// dispatch-cache entry that memoised the old table (ADR-0066).
    #[inline]
    pub(crate) fn pos_light_cache_insert(
        &mut self,
        name: Symbol,
        pkg: Symbol,
        target: crate::runtime::PosLightTarget,
    ) {
        self.bump_pos_light_ic_epoch();
        let generation = self.caches.fn_resolve_gen;
        self.caches
            .pos_light_call_cache
            .insert(generation, (name, pkg), target);
    }

    /// Retire every filled dispatch-cache entry. Cheap: the entries carry the
    /// epoch, so advancing it invalidates them all without touching the table.
    #[inline]
    pub(crate) fn bump_pos_light_ic_epoch(&mut self) {
        // 0 is the "empty entry" marker, so never land on it.
        self.pos_light_ic_epoch = match self.pos_light_ic_epoch.wrapping_add(1) {
            0 => 1,
            e => e,
        };
    }

    /// The `CompiledFunction` address this name last resolved to, when all four
    /// validity tokens still agree (see `CallIcSlot`).
    #[inline]
    fn call_ic_hit(
        &self,
        name_sym: Symbol,
        pkg_sym: Symbol,
        fns_id: u64,
    ) -> Option<*const Arc<CompiledFunction>> {
        // Masked index: in bounds by construction, so no bounds check survives.
        let slot = &self.call_ic[crate::opcode::CallIcSlot::way(name_sym)];
        if slot.epoch == self.pos_light_ic_epoch
            && slot.fns_id == fns_id
            && slot.name == name_sym.id()
            && slot.pkg == pkg_sym.id()
        {
            Some(slot.target as *const Arc<CompiledFunction>)
        } else {
            None
        }
    }

    /// Remember what this name resolved to, for the current epoch.
    #[inline]
    fn call_ic_fill(
        &mut self,
        name_sym: Symbol,
        pkg_sym: Symbol,
        fns_id: u64,
        target: &Arc<CompiledFunction>,
    ) {
        // A table that has never been mutated has no identity to vouch for the
        // address (id 0 is shared by every empty scratch table), so it cannot
        // be cached. In practice such a table has nothing to resolve either.
        if fns_id == 0 {
            return;
        }
        self.call_ic[crate::opcode::CallIcSlot::way(name_sym)] = crate::opcode::CallIcSlot {
            epoch: self.pos_light_ic_epoch,
            fns_id,
            target: target as *const Arc<CompiledFunction> as usize,
            name: name_sym.id(),
            pkg: pkg_sym.id(),
            ..crate::opcode::CallIcSlot::EMPTY
        };
    }

    pub(crate) fn env_callable_is_lexical_override(val: &Value, name: &str) -> bool {
        if let ValueView::Sub(sub) = val.view() {
            let stored = sub.name.as_str();
            // Anonymous block or mismatched name => lexical override.
            stored.is_empty() || stored != name
        } else {
            false
        }
    }

    /// Core type names whose bareword call form `Name(...)` is the type's
    /// COERCION rather than a call to a routine — the set `call_function`
    /// implements a coercion arm for. In Raku a user `sub Int(Str $s) {...}`
    /// does not occlude `Int('42')`; the declaration is reachable only through
    /// the explicitly `&`-sigiled `&Int('42')`.
    ///
    /// Any other type sharing its name with a routine is told apart by the
    /// parser, which compiles `Name(...)` as an invocation of the type object
    /// (`CallSite::invokes_type`).
    pub(crate) fn name_is_core_type_coercer(name: &str) -> bool {
        matches!(
            name,
            "Int"
                | "Num"
                | "Str"
                | "Bool"
                | "Uni"
                | "Rat"
                | "FatRat"
                | "Complex"
                | "Real"
                | "Numeric"
                | "Array"
                | "List"
                | "Hash"
                | "Map"
                | "Set"
                | "SetHash"
                | "Bag"
                | "BagHash"
                | "Mix"
                | "MixHash"
                | "Buf"
                | "Blob"
                | "buf8"
                | "buf16"
                | "buf32"
                | "buf64"
                | "blob8"
                | "blob16"
                | "blob32"
                | "blob64"
        )
    }

    /// Resolve a *pure* lexical `&name` callable for Interpreter-native dispatch
    /// (Track A): a `&code` parameter binding (local slot) or a `my &f = ...`
    /// env binding, for a name with NO same-named package sub / proto / multi
    /// (the shadow case is handled separately via `lexical_override` in
    /// `exec_call_func_op`). Restricted to plain `Sub`/`WeakSub` values —
    /// `Routine` (builtin references like `&r = &return`), `Mixin` (CALL-ME)
    /// and anything else keep the interpreter terminal, whose dispatch handles
    /// their special semantics. Returns `None` for builtin / interpreter-handled
    /// / carrier / control-flow names so precedence is unchanged.
    pub(super) fn lexical_amp_var_callable(
        &mut self,
        code: Option<&CompiledCode>,
        name: &str,
    ) -> Option<Value> {
        if !self.lexical_amp_call_eligible(name) {
            return None;
        }
        let candidate = dispatch_key::with_amp_name(name, |ampname| {
            code.and_then(|c| self.locals_get_by_name(c, ampname))
                // The declaration-scoped binding beats a caller's same-named
                // `my &name` in env, as for a `&name` read.
                .or_else(|| {
                    code.and_then(|c| {
                        self.declared_scope_amp_var_for(c, name, Symbol::intern(name))
                    })
                })
                .or_else(|| self.env().get(ampname).cloned())
                // An imported CODE variable (`our &f is export`, or a sub
                // generated into a module's `EXPORT::` stash) is a lexical of
                // the importing compunit, and the module load restores the
                // caller's scope over its `env` entry once the load finishes.
                // The surviving record is `module_scope_lexicals`, keyed by the
                // packages that compunit declared -- so without this, a bare
                // call to such a name worked from the importing compunit's
                // MAINLINE and then died with "Unknown function" from a `sub`
                // or `method` declared in that same file. This is the code
                // half of the lookup `module_scope_lexical` already serves for
                // a module's own bare `constant`s and sigilless declarations,
                // and it stays properly scoped: the table is consulted for the
                // running package only, so the name does not leak to a
                // compunit that never imported it.
                .or_else(|| self.module_scope_lexical(ampname))
                // A class-body `my &name` is persisted in the owning package's
                // lexical store. Methods run with that package selected, but
                // their compiled bare calls still use the ordinary function
                // opcode, so include the same store used by code-variable
                // reads before declaring the name unknown.
                .or_else(|| self.package_scope_lexical(ampname))
        })
        // An `&` lexical may be a shared cell (ADR-0055 §7.3); the shape
        // filter below must classify the CALLABLE, not the cell.
        .map(|v| v.into_deref());
        candidate.filter(Self::is_lexical_amp_call_target)
    }

    /// The lexical `&name` that shadows a registered routine at this call site,
    /// or the routine a program bound into the setting's stash under `name`.
    /// The sink decision must inspect this same callable after dispatch.
    // Cost: O(1) for a name absent from the routine index and from the
    // CORE-stash binds (one set probe); otherwise bounded registry and
    // lexical-binding probes.
    pub(crate) fn lexical_amp_override_for_call(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Value> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let name_sym = code.const_sym(name_idx);
        // A routine bound into the setting's stash (`&CORE::none := &f`) is
        // what a call of the name reaches when the program declares no
        // routine of its own by that name, as with rakudo's one shared CORE
        // stash (#18779).
        if self.lexicals.our_table().core_routine_bound(name_sym)
            && !code.routine_shadowed_calls.contains(&name_sym)
            && !self.fn_base_name_registered_sym(name, name_sym)
            && !self.has_proto_cached_sym(name, name_sym)
            && !self.has_multi_candidates_cached_sym(name_sym)
            && let Some(bound) = self.core_stash_routine(name)
        {
            return Some(bound);
        }
        // Only look for an override when there is a package routine to shadow.
        // A nearer `sub name` wins over the outer `&name` (#13855).
        if !self.fn_base_name_registered_sym(name, name_sym)
            || code.routine_shadowed_calls.contains(&name_sym)
            || !self.has_declared_function_cached_sym(name, name_sym)
            || self.has_proto_cached_sym(name, name_sym)
            || self.has_multi_candidates_cached_sym(name_sym)
        {
            return None;
        }
        // An exported `&name` is visible throughout the importing unit;
        // a caller's `&name` is visible here only when this code captured it.
        // A routine of a unit that declares `name` itself was written outside
        // the block that imports it (a call in that block reads the block's
        // import set), so an exported `&name` there is its caller's.
        let is_export_override = self.module.export_amp_override_names.contains(&name_sym)
            && !(code.is_routine && self.running_unit_declares_routine(name));
        let amp_sym = dispatch_key::amp_sym(name_sym);
        let candidate = code
            .local_slots_of(amp_sym)
            .first()
            .map(|&slot| self.locals[slot as usize].clone())
            .or_else(|| {
                let captured = code.free_var_syms.contains(&amp_sym)
                    && !self.lexsub_env_binding_is_callers(code, name_sym);
                (is_export_override || captured)
                    .then(|| self.env().get_sym(amp_sym).cloned())
                    .flatten()
                    .filter(|v| captured || !callable_declared_in_unit_of(v, code))
            });
        candidate.filter(|v| Self::env_callable_is_lexical_override(v, name))
    }

    pub(crate) fn lexical_amp_call_eligible(&mut self, name: &str) -> bool {
        if is_control_flow_function_name(name)
            || crate::vm::vm_call_dispatch::is_interpreter_carrier_function(name)
            || self.is_interpreter_handled_function(name)
        {
            return false;
        }
        // A same-named builtin or registered routine makes the lexical
        // ineligible unless the `&name` key was imported here. The name-only
        // probes go first: for the common case of a plain `my &b` none of them
        // holds, and then the imported-alias test (a `format!`, an intern and an
        // env read -- ~1.5k Ir per call) is never needed. It is a pure read, so
        // the order does not change the answer.
        let name_collides = crate::runtime::Interpreter::is_builtin_function(name)
            || self.has_function(name)
            || self.has_proto_cached(name)
            || self.has_multi_candidates_cached(name);
        !name_collides || self.env_key_imported_here(Symbol::intern(&format!("&{name}")))
    }

    /// The value shapes [`Self::lexical_amp_var_callable`] dispatches
    /// directly; anything else keeps the interpreter terminal.
    pub(crate) fn is_lexical_amp_call_target(v: &Value) -> bool {
        matches!(v.view(), ValueView::Sub(_) | ValueView::WeakSub(_))
            || matches!(v.view(), ValueView::Routine { .. })
            || matches!(
                v.view(),
                ValueView::Instance { class_name, .. }
                    if crate::sym_in!(class_name, "Method" | "Submethod" | "Regex")
            )
    }

    /// Resolve a lexical `&infix:<op>` override (a `&infix:<op>` parameter or a
    /// `my &infix:<op>` binding) that shadows the package-level operator. Returns
    /// the bound callable when present, else `None`.
    pub(super) fn lexical_infix_override(
        &mut self,
        code: &CompiledCode,
        infix_name: &str,
    ) -> Option<Value> {
        let candidate = dispatch_key::with_amp_name(infix_name, |ampname| {
            self.locals_get_by_name(code, ampname)
                .or_else(|| self.env().get(ampname).cloned())
        });
        candidate.filter(|v| {
            matches!(
                v.view(),
                ValueView::Sub(_)
                    | ValueView::WeakSub(_)
                    | ValueView::Routine { .. }
                    | ValueView::Mixin(..)
            )
        })
    }

    /// Record the `&`-sigil parameter names of a routine or role signature, so a
    /// call to a same-named routine or operator inside its body bypasses the
    /// name-keyed light-call caches and checks the lexical binding first.
    /// Records both plain names (`foo`) and operator categories (`infix:<@@>`,
    /// as in `role BinaryHeap[&infix:<precedes>]`, #10516); either can shadow a
    /// same-named package routine.
    // Cost: O(p), p = number of parameters (including sub-signatures).
    pub(crate) fn note_amp_param_shadowed_names(&mut self, param_defs: &[crate::ast::ParamDef]) {
        for pd in param_defs {
            if let Some(bare) = pd.name.strip_prefix('&')
                && !bare.is_empty()
            {
                self.lexicals
                    .amp_param_shadowed_names
                    .insert(Symbol::intern(bare));
            }
            if let Some(sub) = &pd.sub_signature {
                self.note_amp_param_shadowed_names(sub);
            }
        }
    }

    /// `CallFuncNamed`: a call site whose literal named args travel out-of-band
    /// (bare values on the stack + a `NamedArgsSpec`). The light-call cache hit
    /// binds them by `Symbol` with zero Pair boxing; every other route
    /// materializes the Pairs in place on the stack and delegates to the
    /// ordinary `exec_call_func_op`, so behavior off the fast path is
    /// byte-identical to the old MakePair form.
    /// See `exec_call_func_op` for the [`CallSite`] it builds.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_call_func_named_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        spec_idx: u32,
        arg_sources_idx: Option<u32>,
        literal_native_args: u32,
        static_arg_types: StaticArgTypes,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let site = CallSite::of_op(
            StaticCallSite::of(code, static_arg_types),
            arg_sources_idx,
            CallArgKinds {
                named: true,
                slip: false,
            },
            literal_native_args,
        );
        self.exec_call_func_named_op_inner(code, name_idx, arity, spec_idx, compiled_fns, &site)
    }

    /// Whether the named light bind of `cf`, once it has the names of `args`
    /// only from `spec`, takes this call: the bind has no way back to the
    /// general binder. An Array/Hash value anywhere may need container
    /// sharing and a Junction may need autothreading, so both are refused.
    /// What a `*%o` would collect is the caller's to judge
    /// (`light_named_slurpy_args_admitted`). `caller_code` is as for
    /// `named_light_call_needs_binder`.
    // Cost: O(a * p), a = arguments, p = parameters.
    pub(super) fn named_light_admits(
        &self,
        cf: &CompiledFunction,
        args: &[Value],
        spec: &crate::opcode::NamedArgsSpec,
        caller_code: Option<&CompiledCode>,
    ) -> bool {
        // An out-of-band value for a `:@x` is no container (those are guarded
        // below), so only the binder can judge it. A user-typed or coercing
        // parameter the light bind cannot take is refused here: past this
        // point the named values have lost their names.
        let refused = super::vm_light_aggregate_params::spec_names_light_aggregate(cf, spec)
            || !super::vm_light_aggregate_params::light_named_aggregates_admitted(cf, args)
            || cf.named_call_plan.as_deref().is_some_and(|plan| {
                !self.light_nominal_named_args_admitted(cf, plan, args, Some(spec))
            })
            || !super::vm_light_aggregate_params::named_light_aggregate_args_admitted(
                cf,
                args,
                Some(spec),
                |pd, arg| self.named_term_arg_admitted(cf, pd, arg, caller_code),
            )
            || args.iter().enumerate().any(|(pos, v)| {
                // A positional `$var` arg arrives VarRef-wrapped; the guard is
                // about the inner value's kind.
                match v.unwrap_varref().view() {
                    // A positional container binds here as it does with the
                    // names in Pairs: only one passed by name can owe its
                    // variable's cell (`named_light_call_needs_binder`).
                    ValueView::Array(..) | ValueView::Hash(..) => {
                        spec.entries.iter().any(|e| e.pos as usize == pos)
                    }
                    // A Slip spreads into the argument list; only the slow
                    // path flattens it.
                    ValueView::Junction { .. } | ValueView::Slip(..) => true,
                    _ => false,
                }
            });
        !refused
    }

    fn exec_call_func_named_op_inner(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        spec_idx: u32,
        compiled_fns: &CompiledFns,
        site: &CallSite,
    ) -> Result<(), RuntimeError> {
        let arg_sources_idx = site.arg_sources_idx;
        crate::vm::vm_stats::record_function_dispatch();
        self.sync_world_wraps();
        self.sync_world_tokens();
        let arity_usize = arity as usize;
        let spec = &code.named_arg_specs[spec_idx as usize];
        // ADR-0113: a frame-lexical callee must not be served by the
        // name-keyed light-call cache below (which could hold a same-named
        // package sub); the materializing fallback reaches its dispatch.
        let frame_lexical = code.lexical_routine_at(name_idx).is_some();
        let mut materialized = false;
        // Fast path: light-call cache hit, spec-aware binding. Mirrors the
        // CallFunc light-cache block, with the container/junction guards
        // folded into one scan (an Array/Hash passed by name may need
        // container sharing; a Junction may need autothreading — both fall
        // back to the materializing slow path).
        if !frame_lexical
            && self.stack.len() >= arity_usize
            && (self.lexicals.amp_param_shadowed_names.is_empty()
                || !self
                    .lexicals
                    .amp_param_shadowed_names
                    .contains(&code.const_sym(name_idx)))
        {
            let name_sym = code.const_sym(name_idx);
            let cur_pkg_sym = self.current_package_sym();
            if let Some((cached_key, cached_fp)) = self
                .caches
                .light_call_cache
                .get(self.caches.fn_resolve_gen, &(name_sym, cur_pkg_sym))
                && let Some(cf) = compiled_fns.get(cached_key)
                && cf.fingerprint == *cached_fp
            {
                let base = self.stack.len() - arity_usize;
                let sources = super::vm_light_named_slurpy::has_light_named_slurpy(cf)
                    .then_some(arg_sources_idx)
                    .flatten()
                    .and_then(|idx| super::vm_call_helpers::decoded_arg_sources(code, idx));
                let needs_slow =
                    !self.named_light_admits(cf, &self.stack[base..], spec, Some(code));
                let sources = sources.as_deref().map(|decode| decode.names.as_slice());
                let mut bare_spec: Option<&crate::opcode::NamedArgsSpec> = Some(spec);
                if !needs_slow
                    && !self.light_named_slurpy_args_admitted(
                        cf,
                        &self.stack[base..],
                        bare_spec,
                        sources,
                    )
                {
                    // A `*%o` holds the containers of variables passed by name:
                    // build the Pairs, which carry them, and bind those.
                    self.materialize_named_args(code, spec, arity_usize, false);
                    materialized = true;
                    bare_spec = None;
                }
                if !needs_slow
                    && (!materialized
                        || !self.named_light_call_needs_binder(
                            cf,
                            &self.stack[base..],
                            sources,
                            Some(code),
                        ))
                {
                    let mut args = self.take_args_scratch();
                    args.extend(self.stack.drain(base..));
                    let cl = crate::runtime::Interpreter::peek_callsite_line(&args);
                    if cl.is_some() {
                        loan_env!(self, set_pending_callsite_line(cl));
                    }
                    let name_str = crate::vm::vm_value_helpers::const_str(code, name_idx);
                    self.bind_named_term_args(cf, &mut args, bare_spec, Some(code));
                    let result = self.call_compiled_function_light_spec(
                        cf,
                        &args,
                        compiled_fns,
                        (name_str, code.const_sym(name_idx)),
                        bare_spec,
                        site,
                    );
                    self.recycle_args_scratch(args);
                    self.stack.push(result?);
                    self.drain_and_reconcile_after_cached_call(code);
                    return Ok(());
                }
            }
        }
        // Fallback: materialize the named Pairs in place, then run the
        // ordinary CallFunc dispatch (which re-records the dispatch stat;
        // subtract nothing — the double count is a stats-only artifact of
        // the fallback and keeps this wrapper branch-free).
        // The VarRef is call-site provenance, not the Pair's value; an
        // already-resolved container inside it is kept (rw binding).
        if !materialized {
            self.materialize_named_args(code, spec, arity_usize, false);
        }
        // `_inner`, not the wrapper: this frame's mask is already published by
        // `exec_call_func_named_op`, and re-entering the wrapper would
        // overwrite it with a zero it was never given.
        let site = CallSite {
            arg_kinds: CallArgKinds {
                named: true,
                slip: crate::vm::vm_call_helpers::stack_args_have_slip(code, arg_sources_idx),
            },
            ..site.clone()
        };
        self.exec_call_func_op_inner(code, name_idx, arity, compiled_fns, &site)
    }

    /// `CallFunc`: build the op's [`CallSite`] (its static argument types,
    /// argument-source descriptor and literal-argument mask) and run the call.
    /// Multi-candidate ranking reads the mask to give a literal the native
    /// `var_type` a source variable would have carried (see the opcode field's
    /// doc and `unwrap_varref_for_dispatch`).
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_call_func_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        arg_sources_idx: Option<u32>,
        literal_native_args: u32,
        static_arg_types: StaticArgTypes,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let kinds = crate::vm::vm_call_helpers::stack_arg_kinds(code, arg_sources_idx);
        // `f(|@a)`: once its slips are spread, a call without descriptors.
        if kinds.slip
            && !kinds.named
            && let Some((arity, named)) = self.spread_args_for_light_call(
                code,
                name_idx,
                arity,
                arg_sources_idx,
                compiled_fns,
            )
        {
            let site = CallSite::of_op(
                StaticCallSite::of(code, StaticArgTypes::NONE),
                None,
                CallArgKinds { named, slip: false },
                0,
            );
            return self.exec_call_func_op_inner(code, name_idx, arity, compiled_fns, &site);
        }
        let site = CallSite::of_op(
            StaticCallSite::of(code, static_arg_types),
            arg_sources_idx,
            kinds,
            literal_native_args,
        );
        self.exec_call_func_op_inner(code, name_idx, arity, compiled_fns, &site)
    }

    /// Whether a call at `code` by constant `name_idx` reaches the name-keyed
    /// light-call caches: no probe ahead of them can claim it.
    // Cost: O(1), the probes.
    pub(super) fn name_reaches_light_caches(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> bool {
        let name_sym = code.const_sym(name_idx);
        let name_str = crate::vm::vm_value_helpers::const_str(code, name_idx);
        !(code.lexical_routine_at(name_idx).is_some()
            || name_sym.flags()
                & (crate::symbol::flags::NQP_OP | crate::symbol::flags::NATIVE_ATOMIC_HELPER)
                != 0
            || name_sym == crate::symbol::wk::callsame()
            || name_sym == crate::symbol::wk::nextsame()
            || (crate::qualified::is_qualified(name_sym)
                && !self.qualified_name_always_visible(name_sym))
            || IncrementOp::from_routine_name(name_str).is_some()
            || self.dispatch.empty_sig_proto_names.contains(&name_sym)
            || code.may_declare_static_view_routine()
            || self.env().frame_activation_binds_routine(name_str)
            || self.name_caches_skipped(name_sym))
    }

    /// The routine the call at `code` by constant `name_idx` with
    /// `arg_sources_idx` would reach through the name-keyed light-call cache
    /// hit (the door kernels and TRIR take) if it ran now, with the name and
    /// package it resolves under. `None` when any probe ahead of that hit could
    /// claim the call (a frame-lexical routine, a frame-activation binding, the
    /// a static view this code declares, a dispatcher builtin, an `nqp::` op or atomic helper,
    /// a qualified name that only a binding in scope may show, an increment
    /// operator, an empty-signature proto, the
    /// cache bypass list), when it has a named or slipped argument, or when
    /// the cache holds no body for it (ADR-19288: a loop kernel calls a sub
    /// kernel only where the generic call would reach it).
    ///
    /// The body is either `compiled_fns`' own or an on-the-fly compiled one
    /// the cache owns: a closure run with no compilation unit's table (a
    /// `start` block, a callback) reaches every unit sub that way, and the
    /// generic call dispatches to that body (#19919).
    // Cost: O(1), the probes of the cache hit.
    pub(super) fn light_cache_callee(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arg_sources_idx: Option<u32>,
        compiled_fns: &CompiledFns,
    ) -> Option<(Arc<CompiledFunction>, Symbol, Symbol)> {
        let name_sym = code.const_sym(name_idx);
        let kinds = crate::vm::vm_call_helpers::stack_arg_kinds(code, arg_sources_idx);
        if kinds.named || kinds.slip || !self.name_reaches_light_caches(code, name_idx) {
            return None;
        }
        if self.caches.pos_light_call_cache_gen != self.caches.fn_resolve_gen {
            self.bump_pos_light_ic_epoch();
            self.caches.pos_light_call_cache_gen = self.caches.fn_resolve_gen;
        }
        let cur_pkg_sym = self.current_package_sym();
        let cf = match self.call_ic_hit(name_sym, cur_pkg_sym, compiled_fns.id()) {
            // SAFETY: as at the cache hit in `exec_call_func_op_inner`: the
            // slot's `fns_id` equals this table's, so the address is into this
            // unmutated table and lives as long as its borrow.
            Some(p) => Arc::clone(unsafe { ic_target(compiled_fns, p) }),
            None => match self
                .caches
                .pos_light_call_cache
                .get(self.caches.fn_resolve_gen, &(name_sym, cur_pkg_sym))
            {
                Some(crate::runtime::PosLightTarget::Compiled { key, fingerprint }) => {
                    let fingerprint = *fingerprint;
                    Arc::clone(
                        compiled_fns
                            .get(key)
                            .filter(|cf| cf.fingerprint == fingerprint)?,
                    )
                }
                Some(crate::runtime::PosLightTarget::Otf { cf }) => Arc::clone(cf),
                None => return None,
            },
        };
        Some((cf, name_sym, cur_pkg_sym))
    }

    /// Whether a call by `name_sym` must bypass the name-keyed light-call
    /// caches (see the comment at its use in `exec_call_func_op_inner`).
    // Cost: O(1), up to three set probes; a qualified name one more.
    #[inline]
    pub(super) fn name_caches_skipped(&self, name_sym: Symbol) -> bool {
        // `V::f` names the module's own package in a module with a `my
        // package V`, and the global `V` elsewhere.
        if self.head_is_module_lexical(name_sym) {
            return true;
        }
        if self.lexicals.amp_param_shadowed_names.is_empty()
            && self.module.export_amp_override_names.is_empty()
        {
            self.module.is_unit_scoped_routine_sym(name_sym)
        } else {
            self.lexicals.amp_param_shadowed_names.contains(&name_sym)
                || self.module.export_amp_override_names.contains(&name_sym)
                || self.module.is_unit_scoped_routine_sym(name_sym)
        }
    }

    fn exec_call_func_op_inner(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        compiled_fns: &CompiledFns,
        site: &CallSite,
    ) -> Result<(), RuntimeError> {
        let arg_kinds = site.arg_kinds;
        let CallArgKinds {
            named: call_has_named,
            slip: call_has_slip,
        } = arg_kinds;
        crate::vm::vm_stats::record_function_dispatch();
        self.sync_world_wraps();
        self.sync_world_tokens();
        // A built-in routine on plain values (`vm_plain_builtin_call.rs`).
        if let Some(answer) = self.try_plain_builtin_call(code, name_idx, arity, site) {
            self.stack.push(answer?);
            return Ok(());
        }
        // `$obj.attr<k> = v`'s write-through builtin, whose common shape
        // stores in place without the general dispatch (the name is
        // internal, so nothing can shadow it).
        if !call_has_named
            && !call_has_slip
            && let Some(positional) = super::vm_index_assign_method_site::index_assign_method_form(
                code.const_sym(name_idx),
            )
            && let Some(done) = self.try_index_assign_method_site(arity, positional)
        {
            return done;
        }
        // `%h{$k}:p` of a plain Hash, whose builtin no routine can hide.
        if matches!(arity, 5 | 6)
            && code.const_sym(name_idx) == crate::symbol::wk::subscript_adverb()
            && self.try_subscript_adverb_site(arity as usize)
        {
            return Ok(());
        }
        if let Some(done) = self.exec_call_func_preamble(code, name_idx, arity, compiled_fns, site)
        {
            return done;
        }
        // If this name is used as a `&`-sigil parameter anywhere, a lexical
        // `&name` binding in the current frame may shadow a same-named package
        // sub. The name-keyed light-call caches cannot represent that, so bypass
        // them and let the slow path's `lexical_override` resolve correctly.
        // Guarded by `is_empty()` so the common (no `&`-param) case is free.
        //
        // A name some loaded compunit kept private to itself
        // (`runtime/unit_private_routines.rs`) is bypassed for the same reason:
        // its resolution depends on the compilation unit currently executing,
        // which a `(name, package)`-keyed cache cannot represent.
        //
        // Same treatment for a name `sub EXPORT` installed an `&name` env
        // override for (`export_amp_override_names`, #8746): the light-call
        // caches would otherwise dispatch straight to the registered package
        // sub of the same name forever, never re-checking the installed
        // override.
        let name_sym = code.const_sym(name_idx);
        let skip_name_caches = self.name_caches_skipped(name_sym);
        // ADR-0054 Slice 4: whether this call site wrote a `|EXPR` argument,
        // decided once from the compile-time descriptor rather than by
        // probing the stack for Slip-shaped values on every cache check
        // below. A plain argument that merely evaluates to a Slip
        // (`f(@a.Slip)`) does not set this, so such a call stays eligible
        // for the light-call / OTF caches instead of forfeiting them. The
        // caller decoded it (`stack_arg_kinds`).
        // Ultra-fast path: positional light-call cache for positional-only functions.
        if !skip_name_caches {
            let name_str = crate::vm::vm_value_helpers::const_str(code, name_idx);
            let name_sym = code.const_sym(name_idx);
            // The entries are generation-tagged and survive a generation
            // change; only the `call_ic` slots, which carry no generation of
            // their own, have to be retired by one (#9073).
            if self.caches.pos_light_call_cache_gen != self.caches.fn_resolve_gen {
                self.bump_pos_light_ic_epoch();
                self.caches.pos_light_call_cache_gen = self.caches.fn_resolve_gen;
            }
            {
                // An OTF-compiled body is owned by the cache rather than by
                // `compiled_fns`, so take an `Arc` handle to it and let the
                // borrow on `self` end before the call below.
                let mut otf_hold: Option<Arc<CompiledFunction>> = None;
                // ADR-0066: ask the direct-mapped dispatch cache first. A hit
                // answers exactly what the two hash probes below would have —
                // the name-keyed `pos_light_call_cache`, then `compiled_fns` —
                // in one masked load and four integer comparisons, with no
                // hashing at all. Those two probes are ~60% of this function's
                // self time on a call-dominated program, and the cost is their
                // dependent loads, so the replacement has to be one load: an
                // earlier per-callsite design that reached its slots through a
                // chunk-side index table measured no better than the probes.
                let fns_id = compiled_fns.id();
                let cur_pkg_sym = self.current_package_sym();
                let mut cached: Option<&Arc<CompiledFunction>> = self
                    .call_ic_hit(name_sym, cur_pkg_sym, fns_id)
                    // SAFETY: `call_ic_hit` yields the address only when the
                    // slot's `fns_id` equals this table's — which proves both
                    // that `compiled_fns` IS the table the address was taken
                    // from (ids come from a global counter and are never
                    // reused) and that it has not been mutated since (every
                    // mutating entry point re-draws the id), so no rehash can
                    // have moved the value. The referent therefore lives at
                    // that address for as long as the borrow of the table.
                    .map(|p| unsafe { ic_target(compiled_fns, p) });
                if cached.is_none() {
                    cached = match self
                        .caches
                        .pos_light_call_cache
                        .get(self.caches.fn_resolve_gen, &(name_sym, cur_pkg_sym))
                    {
                        Some(crate::runtime::PosLightTarget::Compiled { key, fingerprint }) => {
                            let (key, fingerprint) = (*key, *fingerprint);
                            compiled_fns
                                .get(&key)
                                .filter(|cf| cf.fingerprint == fingerprint)
                        }
                        Some(crate::runtime::PosLightTarget::Otf { cf }) => {
                            otf_hold = Some(Arc::clone(cf));
                            None
                        }
                        None => None,
                    };
                    // Only an ahead-of-time body is cached: an OTF body is
                    // owned by the name-keyed cache (not by `compiled_fns`),
                    // so it has no address this slot's `fns_id` could vouch
                    // for, and it already skips the second probe anyway.
                    if let Some(cf) = cached {
                        self.call_ic_fill(name_sym, cur_pkg_sym, fns_id, cf);
                    }
                }
                if let Some(cf) = cached.or(otf_hold.as_ref()) {
                    // A body compiled on the fly declares the subs nested in
                    // it from its own table, which the caller's does not hold.
                    let compiled_fns = otf_hold
                        .as_ref()
                        .and_then(|cf| cf.compiled_fns.as_deref())
                        .unwrap_or(compiled_fns);
                    // What a plain verdict of this call holds, read before the
                    // body can change it.
                    let stamp = self.plain_call_stamp(if otf_hold.is_some() {
                        crate::opcode::CallIcSlot::CACHE_OWNED
                    } else {
                        fns_id
                    });
                    let arity_usize = arity as usize;
                    if self.stack.len() >= arity_usize {
                        // One fused pass over the args (J4d): junction detection
                        // (skip the fast path to allow auto-threading) and the
                        // callsite-line marker peek used to walk the args
                        // separately; both are per-value view checks, so fold
                        // them into a single scan.
                        let stack_args = &self.stack[self.stack.len() - arity_usize..];
                        let mut has_junction = false;
                        let mut has_proxy = false;
                        let mut cl: Option<i64> = None;
                        // Both are tag probes first: an argument decodes
                        // its view only when it is a Pair (#20099).
                        for v in stack_args {
                            if v.passes_junction() {
                                has_junction = true;
                                break;
                            }
                            if cl.is_none() && v.is_any_pair_value() {
                                cl = Self::callsite_line_of_view(&v.view());
                            }
                            // A `Proxy` argument (a `CArray` element ref) is
                            // FETCHed by the general binder; the positional
                            // light bind would type-check the Proxy itself.
                            // The first call is refused by the eligibility
                            // check, but this cache serves every later one.
                            if !has_proxy && super::vm_call_helpers::bound_proxy(v).is_some() {
                                has_proxy = true;
                            }
                        }
                        // ADR-19288: a closed-int-arithmetic routine runs as
                        // a native kernel. Its guards demand plain `Int`
                        // arguments, so a junction or a callsite-line marker
                        // never enters; a decline (or a bail) leaves the stack
                        // as it was for the chain below.
                        //
                        // A parenthesized zero-argument call (`f()`) carries
                        // the parser's callsite-line marker as its only
                        // argument: the kernel takes the call without it. A
                        // kernel reports no line (it bails instead of
                        // throwing), so the marker is only set aside, and put
                        // back for the chain below on a decline.
                        if !call_has_slip && !call_has_named && !has_junction {
                            let marker_only = arity_usize == 1
                                && cl.is_some()
                                && cf.param_defs.is_empty()
                                && !Self::kernel_known_absent(cf);
                            let marker = if marker_only { self.stack.pop() } else { None };
                            if let Some(result) = self.try_call_kernel(
                                cf,
                                name_sym,
                                cur_pkg_sym,
                                arity_usize - marker.is_some() as usize,
                            ) {
                                if marker.is_none() {
                                    self.note_plain_call_verdict(
                                        name_sym,
                                        cur_pkg_sym,
                                        stamp,
                                        crate::opcode::CallIcSlot::PLAIN_KERNEL,
                                    );
                                }
                                self.stack.push(result);
                                self.drain_and_reconcile_after_cached_call(code);
                                return Ok(());
                            }
                            if let Some(marker) = marker {
                                self.stack.push(marker);
                            }
                        }
                        // Slice 2d: array/hash into a plain `$` param must share the
                        // caller's container -> fall through to the slow path.
                        // ADR-0110: a routine the compiler proved typed and
                        // resolved runs its own chunk, which needs none of
                        // the binder, frame, overlay and metadata work the
                        // light path below performs. Tried FIRST, and before
                        // the light path's own admissions, because those
                        // admissions exist to make the general binder
                        // affordable and TRIR does not use it. Declining
                        // touches nothing, so the light chain below is
                        // reached exactly as it was.
                        if cf.trir.is_some()
                            // A parameterless routine runs TRIR only when
                            // `zero_param_trir_ok` says so (#18080).
                            && (!cf.param_defs.is_empty() || crate::vm::vm_call_zero_param::zero_param_trir_ok(cf))
                            // ADR-0110 §3.3's run-time guard: a wrapped
                            // routine must reach its wrapper. This cache never
                            // holds one (its fill skips a wrapped name and a
                            // wrap retires it), so only a pending scope
                            // prototype keeps the chunk out.
                            && !self.dispatch.any_scope_routine_prototype()
                            && !has_junction
                            && !call_has_slip
                            && !call_has_named
                            && (cl.is_none()
                                || Self::is_callsite_line_marker(&self.stack[self.stack.len() - 1]))
                        {
                            // A parenthesized zero-argument call (`f()`)
                            // carries the parser's callsite-line marker last:
                            // record its line as the light path does, and
                            // hand TRIR the arguments without it (#18080).
                            // Restored on a decline, so the chain below sees
                            // the stack exactly as it was.
                            let marker = if cl.is_some() {
                                loan_env!(self, set_pending_callsite_line(cl));
                                self.stack.pop()
                            } else {
                                None
                            };
                            let start =
                                self.stack.len() - (arity_usize - marker.is_some() as usize);
                            if let Some(result) =
                                self.try_call_trir(cf, start, Some(code), compiled_fns)
                            {
                                if marker.is_none() && result.is_ok() {
                                    self.note_plain_call_verdict(
                                        name_sym,
                                        cur_pkg_sym,
                                        stamp,
                                        crate::opcode::CallIcSlot::PLAIN_TRIR,
                                    );
                                }
                                self.stack.push(result?);
                                self.drain_and_reconcile_after_cached_call(code);
                                return Ok(());
                            }
                            if let Some(marker) = marker {
                                self.stack.push(marker);
                            }
                        }
                        // A parameterless routine (#18080) is served as the
                        // general path's resolution-cache hit serves it, never
                        // by the positional-light bind below, whose gate admits
                        // only a non-empty signature.
                        let zero_param = cf.param_defs.is_empty();
                        if zero_param
                            && !has_junction
                            && !call_has_slip
                            && !call_has_named
                            && crate::vm::vm_call_zero_param::is_cached_zero_param_routine(
                                cf, name_str,
                            )
                        {
                            return self.call_zero_param_routine(
                                code,
                                cf,
                                name_str,
                                name_sym,
                                arity_usize,
                                compiled_fns,
                            );
                        }
                        if !zero_param
                            && !has_junction
                            && !has_proxy
                            && !call_has_slip
                            && !call_has_named
                            && self.cached_light_args_admitted(
                                code,
                                cf,
                                self.stack.len() - arity_usize,
                                cl.is_some()
                                    && Self::is_callsite_line_marker(
                                        &self.stack[self.stack.len() - 1],
                                    ),
                            )
                        {
                            // Bind straight out of the stack (no args buffer):
                            // the callee takes the arguments in place from
                            // `stack[start..]` and truncates back to `start` on
                            // every exit path. The previous pooled buffer cost a
                            // `Vec::extend` of the drained slots plus a second
                            // pool round-trip and drop loop per call, ~7% of
                            // `bench-fib` on the hottest dispatch path.
                            let start = self.stack.len() - arity_usize;
                            if cl.is_some() {
                                loan_env!(self, set_pending_callsite_line(cl));
                                // The line has been read off the synthetic
                                // `__mutsu_test_callsite_line` Pair the parser
                                // appends (last) to every parenthesized
                                // zero-argument call; it is not an argument, so
                                // drop it before the binder counts it. Doing it
                                // here rather than in the binder keeps it off
                                // the hot path: the scan above already told us
                                // whether there is one to look for.
                                if Self::is_callsite_line_marker(&self.stack[self.stack.len() - 1])
                                {
                                    self.stack.pop();
                                }
                            }
                            let result = self.call_compiled_function_positional_light_at(
                                cf,
                                start,
                                compiled_fns,
                                (name_str, code.const_sym(name_idx)),
                                Some(code),
                                site,
                            );
                            if cl.is_none() && result.is_ok() {
                                self.note_plain_call_verdict(
                                    name_sym,
                                    cur_pkg_sym,
                                    stamp,
                                    crate::opcode::CallIcSlot::PLAIN_LIGHT,
                                );
                            }
                            self.stack.push(result?);
                            // Slice F: drain any captured-outer writes the body
                            // recorded through to this caller frame's local slots
                            // (the slow dispatch path drains too; the cached fast
                            // path must as well or a second call's write is lost).
                            // The env_dirty-gated reconcile also catches a
                            // *nested* callee's captured-outer write (multi-frame
                            // accumulation), which the single-frame drain misses.
                            // The reconcile is free for a pure call (env not
                            // dirtied — e.g. fib).
                            self.drain_and_reconcile_after_cached_call(code);
                            return Ok(());
                        }
                    }
                }
            }
        }

        self.exec_call_func_op_general(code, name_idx, arity, skip_name_caches, compiled_fns, site)
    }

    /// The cold checks `exec_call_func_op_inner` makes before its call caches:
    /// a frame-lexical routine, a `&name` binding, the `nqp::`/atomic/dispatcher
    /// primitives, a qualified name, a user `++`/`--` multi and an empty-signature
    /// proto. `Some` when one of them answered the call. Out of line so their
    /// locals (`format!` strings, a `Vec<String>` of type names) are not in the
    /// frame every Raku call holds while its callee runs (#9924).
    #[inline(never)]
    fn exec_call_func_preamble(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Option<Result<(), RuntimeError>> {
        let arg_sources_idx = site.arg_sources_idx;
        let call_has_named = site.arg_kinds.named;
        // ADR-0113: a frame-lexical routine is resolved at compile time and is
        // in no registry the name-keyed dispatch below could consult.
        let lexical = code.lexical_routine_at(name_idx);
        // The registry holds the candidates of the family for this call.
        let family_by_name =
            lexical.is_some() && self.lexicals.lexical_family_by_name.take() == lexical;
        if let Some(r) = lexical
            && !family_by_name
        {
            match self.exec_frame_lexical_call(
                code,
                r,
                FrameLexicalCallSite {
                    arity,
                    arg_sources_idx,
                    track_sources: true,
                    call_has_named,
                },
                compiled_fns,
                site,
            ) {
                Ok(Some(result)) => {
                    self.stack.push(result);
                    return Some(Ok(()));
                }
                Ok(None) => {
                    if let Some(family) = self.lexical_family(r) {
                        return Some(self.with_lexical_family_registered(
                            r.name,
                            &family,
                            |this| {
                                this.lexicals.lexical_family_by_name = Some(r);
                                this.exec_call_func_op_inner(
                                    code,
                                    name_idx,
                                    arity,
                                    compiled_fns,
                                    site,
                                )
                            },
                        ));
                    }
                }
                Err(e) => return Some(Err(e)),
            }
        }
        // A block-declared routine's body calling a sibling routine of its
        // block: the declaring activation's capture binds it as `&name`
        // (#13037), which the code-variable call resolves through the frame's
        // static link ahead of the registry's latest-activation routine.
        // `++`/`--` are ranked against their core candidates first (below):
        // an imported family the frame binds as `&prefix:<++>` would get the
        // operand's value, and the core increment of it would be lost.
        // The activation probe goes first: it is almost always a flag test,
        // where the operator-name match reads the name's text.
        // A `my multi` family of the running routine hides what its activation
        // captured: the outer family alone (#25652).
        if !family_by_name
            && self
                .env()
                .frame_activation_binds_routine(crate::vm::vm_value_helpers::const_str(
                    code, name_idx,
                ))
            && IncrementOp::from_routine_name(crate::vm::vm_value_helpers::const_str(
                code, name_idx,
            ))
            .is_none()
        {
            return Some(self.exec_call_on_code_var_op(
                code,
                name_idx,
                arity,
                arg_sources_idx,
                CodeVarSite::default(),
                CodeVarBinding::ByName,
                compiled_fns,
            ));
        }
        // A routine this very code declares below its unit's top level, with
        // a static view, runs as its code object of this activation, linked
        // to the declaring scope (ADR-12529 A1 (b)).
        if let Some(done) =
            self.try_static_view_call(code, name_idx, arity, arg_sources_idx, compiled_fns)
        {
            return Some(done);
        }
        // An argument-less `callsame` / `nextsame` that nothing shadows goes
        // straight to the builtin (see `vm_call_dispatcher_builtin`). With no
        // real arguments there are no argument sources to honour.
        if arity <= 1
            && let Some(done) =
                self.try_dispatcher_builtin_call(code, code.const_sym(name_idx), arity)
        {
            return Some(done);
        }
        // An `nqp::` op is a compiler-known primitive in a reserved namespace:
        // nothing below can answer it differently than the op table, so it
        // goes there directly (see `exec_nqp_call_op`). One memoized flag
        // byte on the callee symbol decides.
        if code.const_sym(name_idx).flags() & crate::symbol::flags::NQP_OP != 0 {
            return Some(self.exec_nqp_call_op(code, name_idx, arity, arg_sources_idx));
        }
        // A native atomic helper (`⚛`-operators, `cas`) is the same kind of
        // compiler-emitted primitive in a reserved namespace: it goes to its
        // handler directly (see `exec_atomic_helper_call_op`).
        if arg_sources_idx.is_none()
            && code.const_sym(name_idx).flags() & crate::symbol::flags::NATIVE_ATOMIC_HELPER != 0
        {
            return Some(self.exec_atomic_helper_call_op(code, name_idx, arity));
        }
        // #7797: same package-qualification gate as `exec_get_bare_word_op`
        // (see its comment), applied to a qualified sub CALL (`Pkg::sub(...)`)
        // rather than a bareword term -- a call name never reaches that
        // function, so the two chokepoints need the same check independently.
        if crate::qualified::is_qualified(code.const_sym(name_idx))
            && !self.qualified_name_always_visible(code.const_sym(name_idx))
        {
            let name_str = crate::vm::vm_value_helpers::const_str(code, name_idx);
            if !self.qualified_name_visible_here(name_str) {
                return Some(Err(RuntimeError::new(format!(
                    "Could not find symbol '{}'",
                    name_str,
                ))));
            }
        }
        // `++`/`--` reach here as a call only because a user declared a `multi`
        // for the operator; the native implementation is one candidate of that
        // multi (rakudo's `Int:D`/`Bool`/`Num:D`/... core candidates), so rank
        // it against the user's before dispatching. When the core candidate
        // wins, the increment runs here, through the `VarRef` the call site
        // already wrapped the operand in — the only place that can both mutate
        // for the builtin and leave the variable alone when a (non-`is rw`)
        // user candidate wins.
        if arity == 1 && !self.stack.is_empty() {
            let name_str = crate::vm::vm_value_helpers::const_str(code, name_idx);
            if let Some(op) = IncrementOp::from_routine_name(name_str) {
                let arg = self.stack[self.stack.len() - 1].clone();
                if self.core_increment_candidate_wins(name_str, std::slice::from_ref(&arg))
                    == Some(true)
                {
                    self.stack.pop();
                    // An attribute operand (`++$!x`) is read-modify-written
                    // through its backing cell, exactly as the increment
                    // opcodes do around `exec_scalar_incdec_op`.
                    //
                    // A whole variable operand steps the variable's own
                    // container through the increment opcodes' body, so the
                    // write lands where the variable lives (a promoted rw
                    // cell, a sigilless alias, a captured outer) and nothing
                    // is written back by name (ADR-19693 D1).
                    if let Some((sym, _, None)) = arg.as_varref()
                        && !sym.as_str().contains("\u{0}idx\u{0}")
                    {
                        let name = sym.resolve();
                        let slot = self.find_local_slot(code, &name).map(|s| s as u32);
                        let k = crate::vm::vm_scalar_incdec::IncDec {
                            increment: op.increments(),
                            prefix: !op.yields_old_value(),
                        };
                        if let Err(e) = self.exec_scalar_incdec_named(code, &name, sym, slot, k) {
                            return Some(Err(e));
                        }
                        return Some(Ok(()));
                    }
                    let result = match self.run_core_increment(op, &arg) {
                        Ok(result) => result,
                        Err(e) => return Some(Err(e)),
                    };
                    self.apply_pending_rw_writeback(code);
                    self.stack.push(result);
                    return Some(Ok(()));
                }
            }
        }
        // An empty-signature proto (`proto bar {*}`) gates the whole dispatch:
        // a call with positional arguments can never reach a candidate. Reject
        // it here, before the light-call caches would dispatch directly to a
        // multi candidate. Guarded by `is_empty()` so the common case is free.
        if !self.dispatch.empty_sig_proto_names.is_empty()
            && self
                .dispatch.empty_sig_proto_names
                .contains(&code.const_sym(name_idx))
            // Re-verify against the registry: the name-only set can go stale
            // (an EVAL-scoped `proto bar {*}` must not veto an unrelated
            // mainline `bar`), so only gate while an empty-sig proto is still
            // the visible one.
            && self
                .resolve_proto_function(crate::vm::vm_value_helpers::const_str(code, name_idx))
                .is_some_and(|p| p.empty_sig)
        {
            let arity_usize = arity as usize;
            if self.stack.len() >= arity_usize {
                let stack_args = &self.stack[self.stack.len() - arity_usize..];
                let positional_types: Vec<String> = stack_args
                    .iter()
                    .filter(|a| {
                        !Self::is_callsite_line_marker(a)
                            && !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..))
                    })
                    .map(crate::value::types::what_type_name)
                    .collect();
                if !positional_types.is_empty() {
                    let name_str = crate::vm::vm_value_helpers::const_str(code, name_idx);
                    let msg = format!(
                        "Calling {}({}) will never work with signature of the proto ()",
                        name_str,
                        positional_types.join(", ")
                    );
                    let mut attrs = std::collections::HashMap::new();
                    attrs.insert("message".to_string(), Value::str(msg.clone()));
                    attrs.insert("objname".to_string(), Value::str(name_str.to_string()));
                    attrs.insert("signature".to_string(), Value::str("()".to_string()));
                    let mut err = RuntimeError::new(msg);
                    err.exception = Some(Box::new(Value::make_instance(
                        crate::sym!("X::TypeCheck::Argument"),
                        attrs,
                    )));
                    return Some(Err(err));
                }
            }
        }
        None
    }

    /// What `exec_call_func_op_inner` does when no positional light-call cache
    /// took the call: the multi/named/OTF caches, then the general resolution.
    /// Out of line so the frame a recursive call holds while its callee runs is
    /// the fast path's, not this path's (#9924).
    #[inline(never)]
    fn exec_call_func_op_general(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        skip_name_caches: bool,
        compiled_fns: &CompiledFns,
        site: &CallSite,
    ) -> Result<(), RuntimeError> {
        let arg_sources_idx = site.arg_sources_idx;
        let arg_kinds = site.arg_kinds;
        let CallArgKinds {
            named: call_has_named,
            slip: call_has_slip,
        } = arg_kinds;
        // `$obj.attr = v` through a plain generated `is rw` accessor
        // (`vm_accessor_write_lane.rs`).
        if !skip_name_caches
            && !call_has_slip
            && !call_has_named
            && let Some(result) = self.try_plain_accessor_assign(code, name_idx, arity)
        {
            return result;
        }
        // `callwith(...)` / `nextwith(...)` with plain arguments
        // (`vm_call_dispatcher_builtin`).
        if !call_has_slip
            && !call_has_named
            && let Some(result) = self.try_dispatcher_builtin_call_with(
                code,
                code.const_sym(name_idx),
                arity,
                arg_sources_idx,
            )
        {
            return result;
        }
        // An `is native` routine this site already reached the same way
        // (`vm_native_routine_site.rs`, #22471).
        if !call_has_named
            && !call_has_slip
            && let Some(result) = self.try_native_routine_site(code, name_idx, arity)
        {
            return result;
        }
        if !call_has_named
            && !call_has_slip
            && let Some(result) = self.try_core_sub_over_wrapped_method(code, name_idx, arity)
        {
            return result;
        }
        // A built-in routine this site already reached through the whole
        // ladder below (#18028).
        if !skip_name_caches
            && !call_has_slip
            && let Some(result) =
                self.try_native_call_site(code, name_idx, arity, compiled_fns, site)
        {
            return result;
        }
        // A multi call whose winner this site's argument types already
        // resolved runs it through the positional light bind directly
        // (`vm_multi_light_call.rs`, #10109). After the plain caches above,
        // which a multi name never enters, so a plain sub pays nothing.
        if !skip_name_caches
            && !call_has_slip
            && self.try_multi_light_call(
                (Some(code), true),
                code.const_sym(name_idx),
                arity,
                compiled_fns,
                site,
            )?
        {
            return Ok(());
        }
        // Light-call cache check for named-param functions.
        if !skip_name_caches {
            let name_sym = code.const_sym(name_idx);
            {
                let cur_pkg_sym = self.current_package_sym();
                if let Some((cached_key, cached_fp)) = self
                    .caches
                    .light_call_cache
                    .get(self.caches.fn_resolve_gen, &(name_sym, cur_pkg_sym))
                    && let Some(cf) = compiled_fns.get(cached_key)
                    && cf.fingerprint == *cached_fp
                {
                    let arity_usize = arity as usize;
                    // Slice 2d (named follow-up): an `@`/`%` variable passed by
                    // name to a plain `$` named param must share the caller's
                    // container; the named light path binds a copy. Decode the
                    // arg sources lazily (only on a named-cache hit) so the
                    // common path pays nothing.
                    let named_share = self.stack.len() >= arity_usize && {
                        let decoded = self.decode_arg_sources(code, arg_sources_idx);
                        self.named_light_call_needs_binder(
                            cf,
                            &self.stack[self.stack.len() - arity_usize..],
                            decoded.as_deref(),
                            Some(code),
                        )
                    };
                    // Junction autothreading happens in the slow dispatch
                    // (maybe_autothread_func_call), which this cache hit
                    // bypasses, for a positional and for a named argument.
                    let has_junction = self.stack.len() >= arity_usize
                        && self.stack[self.stack.len() - arity_usize..]
                            .iter()
                            .any(super::vm_call_autothread::arg_may_thread);
                    if self.stack.len() >= arity_usize
                        && !named_share
                        && !has_junction
                        && !call_has_slip
                    {
                        let start = self.stack.len() - arity_usize;
                        // Pooled args buffer (J4d): `drain(..).collect()` was one
                        // malloc/free per call; take one from the args-scratch
                        // pool instead (mirrors the positional cached path).
                        let mut args = self.take_args_scratch();
                        args.extend(self.stack.drain(start..));
                        // Extract callsite line for deprecation tracking
                        let cl = crate::runtime::Interpreter::peek_callsite_line(&args);
                        if cl.is_some() {
                            loan_env!(self, set_pending_callsite_line(cl));
                        }
                        let name_str = crate::vm::vm_value_helpers::const_str(code, name_idx);
                        self.bind_named_term_args(cf, &mut args, None, Some(code));
                        let result = self.call_compiled_function_light(
                            cf,
                            &args,
                            compiled_fns,
                            name_str,
                            code.const_sym(name_idx),
                            site,
                        );
                        self.recycle_args_scratch(args);
                        self.stack.push(result?);
                        // Slice F: drain captured-outer writes through to this
                        // caller frame's local slots (see the positional-light
                        // cached path above). The env_dirty-gated reconcile also
                        // covers a nested callee's captured-outer write
                        // (multi-frame accumulation).
                        self.drain_and_reconcile_after_cached_call(code);
                        return Ok(());
                    }
                }
            }
        }

        // OTF-compiled function cache check: for user-defined functions that
        // were compiled on-the-fly (not in compiled_fns), use the cached
        // compiled form to avoid the expensive interpreter fallback.
        // The body is `Arc`-shared, so releasing the borrow on `self` costs one
        // refcount bump; the entry stays in the table (it used to be `remove`d
        // and re-`insert`ed around every call, memcpying a ~1 kB
        // `CompiledFunction` twice per call — see `otf_call_cache`'s doc).
        // A compunit-private routine is answered by the cache too, under the
        // unit it was resolved in (`otf_unit_key`); every other reason a name
        // skips the name caches keeps it off this one as well.
        let otf_unit = if !skip_name_caches {
            Some(None)
        } else {
            self.otf_unit_private_key(code, code.const_sym(name_idx))
                .map(Some)
        };
        if let Some(otf_unit) = otf_unit {
            let name_str = crate::vm::vm_value_helpers::const_str(code, name_idx);
            let name_sym = code.const_sym(name_idx);
            {
                // Skip this type-blind name-keyed fast cache for multi names: the
                // right candidate depends on argument types, which this cache
                // does not key on (the multi fork resolves per-call via
                // resolve_function_with_types instead). Guard the lookup, not the
                // gen check, so a multi call never clears the whole cache.
                // An entry is only reusable from the package it was resolved
                // under (PLAN 8.22): a `unit module Foo`'s non-exported sub must
                // not stay callable by its bare name once control returns to the
                // consumer's GLOBAL scope. The callsite package (and a private
                // routine's unit) is part of the key, so calls of one name from
                // several packages keep one entry each instead of evicting each
                // other.
                let cur_pkg_sym = self.current_package_sym();
                if !self.has_multi_candidates_cached_sym(name_sym)
                    && let Some((def_pkg_sym, cf)) = self
                        .caches
                        .otf_call_cache
                        .get(
                            self.caches.fn_resolve_gen,
                            &(name_sym, cur_pkg_sym, otf_unit),
                        )
                        .map(|entry| (entry.def_pkg, Arc::clone(&entry.cf)))
                {
                    let arity_usize = arity as usize;
                    // A Junction argument must reach the slow dispatch, which
                    // autothreads it: none of this hit's three call routes
                    // does, so the named one bound the Junction itself and
                    // refused it against `Any` (#18198).
                    let stack_has_junction = self.stack.len() >= arity_usize
                        && self.stack[self.stack.len() - arity_usize..]
                            .iter()
                            .any(super::vm_call_autothread::arg_may_thread);
                    if self.stack.len() >= arity_usize && !call_has_slip && !stack_has_junction {
                        let start = self.stack.len() - arity_usize;
                        // Pooled args buffer (mirrors the two light-call cached
                        // paths above): `drain(..).collect()` was one malloc/free
                        // per call on this path, which every block-local sub call
                        // takes. Only the cold `call_compiled_function_named` arm
                        // consumes the `Vec`; the light arms borrow it and it goes
                        // back to the args-scratch pool below.
                        let mut args = self.take_args_scratch();
                        args.extend(self.stack.drain(start..));

                        // Extract callsite line for deprecation tracking
                        let cl = crate::runtime::Interpreter::peek_callsite_line(&args);
                        if cl.is_some() {
                            loan_env!(self, set_pending_callsite_line(cl));
                        }

                        // Slice 2d: array/hash passed to a plain `$` param must
                        // share the caller's container -> force the slow binding
                        // path (the slot-only fast paths bind a detached copy).
                        // The named variant (`f(n => @a)` into `:$n`) needs the
                        // arg-source table to find the caller variable, so decode
                        // it here (only on an otf-cache hit).
                        let decoded_sources = self.decode_arg_sources(code, arg_sources_idx);
                        let named_share = self.named_light_call_needs_binder(
                            &cf,
                            &args,
                            decoded_sources.as_deref(),
                            Some(code),
                        );
                        // Run the body against the routine's OWN nested-sub
                        // table when it carries one, exactly as the uncached
                        // `compile_and_call_function_def` does (ADR-0019
                        // C6e-3c): the caller's table cannot resolve a nested
                        // `RegisterSub` key of a routine compiled elsewhere,
                        // which a plan-compiled module sub reaching this cache
                        // routinely is.
                        let body_fns = cf.compiled_fns.clone();
                        let compiled_fns = body_fns.as_deref().unwrap_or(compiled_fns);
                        let result = if !named_share
                            && crate::vm::vm_call_eligibility::is_light_call_eligible(
                                &cf,
                                name_str,
                                super::vm_call_eligibility::LightBindTrust::OnlyRoutine,
                            ) {
                            self.bind_named_term_args(&cf, &mut args, None, Some(code));
                            self.call_compiled_function_light(
                                &cf,
                                &args,
                                compiled_fns,
                                name_str,
                                name_sym,
                                site,
                            )
                        } else if !call_has_named
                            // The positional gate asks about every argument
                            // itself. `named_share` is about the named bind,
                            // which refuses more: the topic for a `\x`.
                            //
                            // This cache holds no multi candidate.
                            && self.is_positional_light_call_eligible_where(
                                &cf,
                                name_str,
                                Self::positional_light_argc(&args),
                                &args,
                                Some(code),
                                super::vm_call_eligibility::LightBindTrust::OnlyRoutine,
                            )
                        {
                            // Promote to the ultra-fast positional cache at the
                            // top of this function, so the next call skips this
                            // whole preamble (eligibility re-analysis, arg-source
                            // decode, junction/slip/share re-scans) instead of
                            // re-deriving it per call. `has_junction` /
                            // `stack_args_have_slip` / the share checks above are
                            // per-CALL properties, and that path re-checks all of
                            // them in its own fused scan before dispatching.
                            // Not for a compunit-private name: that cache is
                            // not keyed by unit, and the name never reads it.
                            if otf_unit.is_none() {
                                self.pos_light_cache_insert(
                                    name_sym,
                                    cur_pkg_sym,
                                    crate::runtime::PosLightTarget::Otf {
                                        cf: Arc::clone(&cf),
                                    },
                                );
                            }
                            self.call_compiled_function_positional_light(
                                &cf,
                                &args,
                                compiled_fns,
                                (name_str, name_sym),
                                Some(code),
                                site,
                            )
                        } else {
                            // The body must run under its *defining* package, not
                            // the callsite's (see `otf_call_cache`'s doc comment).
                            self.dispatch.push_samewith_context(name_str, None, None);
                            let pushed_dispatch = loan_env!(
                                self,
                                push_multi_dispatch_frame_sym(name_str, name_sym, &args, site)
                            );
                            // The named-share writeback reads the arg sources:
                            // the call site hands them to the bind.
                            self.dispatch.discard_pending_call_arg_sources();
                            let r = self.call_compiled_function_named(
                                &cf,
                                std::mem::take(&mut args),
                                compiled_fns,
                                def_pkg_sym,
                                name_sym,
                                &site.with_arg_sources(
                                    decoded_sources.map(crate::opcode::ArgSourceNames::shared),
                                ),
                            );
                            self.dispatch.set_pending_call_arg_sources(None);
                            self.dispatch.pop_samewith_context();
                            if pushed_dispatch {
                                self.dispatch.pop_multi_dispatch();
                            }
                            r
                        };
                        self.recycle_args_scratch(args);
                        let result = result?;
                        // Slice F: drain this frame's recorded captured-outer
                        // writes, plus (env_dirty-gated) reconcile to catch a
                        // nested callee's captured-outer write that the
                        // single-frame drain misses (multi-frame accumulation).
                        self.drain_and_reconcile_after_cached_call(code);
                        self.stack.push(result);
                        // Slice 6.3 step 2: all three sub-cases now signal env_dirty
                        // precisely — light / positional_light via their scoped-overlay
                        // merge, and the named sub-case via call_compiled_function_named's
                        // return merge. No blanket mark needed.
                        return Ok(());
                    }
                }
            }
        }

        // If there's a lexical `&name` override — either as a compiled local
        // slot (e.g. from a `&foo` parameter binding) or in the env — it
        // shadows package-level subs. Skip the fast path and dispatch via
        // the lexical callable below.
        let lexical_override = self.lexical_amp_override_for_call(code, name_idx);
        let has_lexical_override = lexical_override.is_some();
        // Early fast path: for cached zero-arg compiled functions, skip ALL the
        // expensive arg processing, CALL-ME check, wrap chain check, autothread, etc.
        // Only the callsite line pair (if present) needs to be popped from the stack.
        if !has_lexical_override && arity <= 1 {
            let name_str = crate::vm::vm_value_helpers::const_str(code, name_idx);
            let name_sym = code.const_sym(name_idx);
            let cache_key = (
                name_sym,
                self.current_package_sym(),
                0usize,
                Vec::<&'static str>::new(),
            );
            let use_cache = !self.has_multi_candidates_cached_sym(name_sym)
                && !self.head_is_module_lexical(name_sym);
            if use_cache
                && !self.routine_is_wrapped_mut(name_str)
                && !loan_env!(self, routine_is_test_assertion_by_name(name_str, &[]))
                && let Some((cached_key, cached_fp, _)) = self
                    .caches
                    .fn_resolve_cache
                    .get(self.caches.fn_resolve_gen, &cache_key)
                && let Some(cf) = compiled_fns.get(cached_key)
                && cf.fingerprint == *cached_fp
                && crate::vm::vm_call_eligibility::is_fast_call_eligible(cf, name_str)
                && !cf.is_raw
            {
                // Name the routine in the name-keyed light cache, whose hit
                // path serves it ahead of this whole preamble (#18080): TRIR
                // first, then `call_zero_param_routine`, as here.
                if !skip_name_caches {
                    let cur_pkg_sym = self.current_package_sym();
                    if self
                        .caches
                        .pos_light_call_cache
                        .get(self.caches.fn_resolve_gen, &(name_sym, cur_pkg_sym))
                        .is_none()
                    {
                        let target = crate::runtime::PosLightTarget::Compiled {
                            key: *cached_key,
                            fingerprint: cf.fingerprint,
                        };
                        self.pos_light_cache_insert(name_sym, cur_pkg_sym, target);
                    }
                }
                return self.call_zero_param_routine(
                    code,
                    cf,
                    name_str,
                    name_sym,
                    arity as usize,
                    compiled_fns,
                );
            }
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        let name_sym = code.const_sym(name_idx);
        let arity = arity as usize;
        if self.stack.len() < arity {
            return Err(RuntimeError::new("Interpreter stack underflow in CallFunc"));
        }
        let start = self.stack.len() - arity;
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // The arguments exactly as a resolution-cache hit would hand them to
        // TRIR (`VarRef`-tagged, unspread), so the call that resolves the
        // name can enter a TRIR routine too (`trir/entry_values.rs`). Only a
        // positional-only call without a `|` argument has that shape.
        let trir_args = (!call_has_named && !call_has_slip).then(|| raw_args.clone());
        // ADR-0054 S2: spread only the positions the caller wrote as
        // `|EXPR` -- decided by call-site syntax, not by a value merely
        // evaluating to a Slip (`f(@a.Slip)` stays one argument).
        let decoded_sources = self.decode_arg_sources(code, arg_sources_idx);
        let (args, arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax(
            code,
            raw_args,
            arg_sources_idx,
            decoded_sources,
        );
        let args = self.normalize_call_args_for_target(code, &name, name_sym, args);
        let (args, callsite_line) = self.sanitize_call_args_owned(args);
        // Don't auto-FETCH Proxy args for callees that take their arguments as
        // CONTAINERS by contract, or when in lvalue assignment context
        // (e.g. `f() = 42` calls f with in_lvalue_assignment=true).
        let skip_proxy_fetch =
            crate::vm::vm_call_helpers::callee_takes_arg_containers(name.as_str())
                || self.in_lvalue_assignment;
        let args = if skip_proxy_fetch {
            args
        } else {
            self.auto_fetch_proxy_args_for_callee(name.as_str(), args)?
        };
        loan_env!(self, set_pending_callsite_line(callsite_line));
        // `nqp::` ops are compiler-known primitives in a RESERVED namespace: no
        // user routine can be declared there, so none of the resolution that
        // follows — the proto/multi candidate scans, the native-function tables,
        // and finally the interpreter's builtin fallback chain — can ever answer
        // differently than the op table does. Walking it anyway cost three
        // by-name `resolve_function_with_types` calls plus two full O(registry)
        // `has_multi_candidates` scans per op, which is most of why the vendored
        // `Test.rakumod` was ~40x slower per assertion than rakudo's: `proclaim`
        // runs four `nqp::join`/`nqp::split` calls for every single assertion
        // (vendor-real-test-module-flip, #7554).
        //
        // Placed after the argument normalization above, not before it, so the
        // ops still see exactly the arguments they saw when they were reached
        // through `call_function` — `nqp::eqaddr(Int, Int)` depends on the
        // `VarRef` unwrapping that `normalize_call_args_for_target` applies to
        // an unregistered name.
        if let Some(op) = name.strip_prefix("nqp::") {
            let result = self.dispatch_nqp_op(op, &args)?;
            self.stack.push(result);
            return Ok(());
        }
        // An unshadowed one-argument `make` goes straight to the builtin
        // (`try_make_builtin_call`), after the same argument normalization.
        if name_sym == crate::symbol::wk::make() {
            let generation = self.types.registry_write_generation();
            if let Some(result) = self.try_make_builtin_call(code, name_sym, &args) {
                let value = result?;
                // The site remembers the lane (`ROUTE_MAKE`), so its next
                // call skips the funnel ahead of it (`try_native_call_site`).
                if !skip_name_caches
                    && !call_has_slip
                    && !call_has_named
                    && self.types.registry_write_generation() == generation
                {
                    code.native_call_sites.remember(
                        code.constants.len(),
                        name_idx as usize,
                        generation,
                        super::vm_native_call_site::ROUTE_MAKE,
                    );
                }
                self.stack.push(value);
                return Ok(());
            }
        }
        // A lexically-bound `&callsame`/`&callwith`/`&nextsame`/`&nextwith`/
        // `&samewith` (`my &callwith := -> ... { ... }`) shadows the built-in
        // dispatcher routine of the same name (roast advent2013-day21.t pointy
        // block). These names are control-flow builtins, so the normal
        // `lexical_amp_var_callable` path excludes them; check the binding
        // explicitly here and call it as an ordinary sub.
        if matches!(
            name.as_str(),
            "callsame" | "callwith" | "nextsame" | "nextwith" | "samewith"
        ) {
            let ampname = format!("&{}", name);
            if let Some(callable) = self
                .locals_get_by_name(code, &ampname)
                .or_else(|| self.env().get(&ampname).cloned())
                // A binding a closure captured is a shared cell (ADR-0055
                // §7.3): a `my &callsame` of a block around a class whose
                // method calls it (#22307). Classify the callable, not the cell.
                .map(Value::into_deref)
                .filter(|v| matches!(v.view(), ValueView::Sub(_) | ValueView::WeakSub(_)))
            {
                let result = self.vm_call_sub_value(callable, args)?;
                self.apply_pending_rw_writeback(code);
                self.stack.push(result);
                return Ok(());
            }
        }
        // Check if there's a CALL-ME override from trait_mod mixin
        // `Symbol::lookup`, not `intern`: an env key is always an interned
        // symbol, so a `&name` that was never interned cannot be bound.
        let call_me_override = dispatch_key::with_amp_name(&name, |amp| {
            Symbol::lookup(amp).and_then(|sym| self.env().get_sym(sym).cloned())
        })
        .and_then(|callable| {
            let has_call_me = if let ValueView::Mixin(_, mixins) = callable.view() {
                mixins.keys().any(|key| {
                    key.strip_prefix("__mutsu_role__")
                        .is_some_and(|rn| self.types.role_has_method(rn, "CALL-ME"))
                })
            } else {
                false
            };
            if has_call_me { Some(callable) } else { None }
        });
        // Junction auto-threading for function call arguments:
        // If any positional arg is a Junction and the function parameter doesn't accept
        // Junction (i.e., not typed as Mu or Junction), auto-thread over the junction.
        if let Some(autothread_result) =
            self.maybe_autothread_func_call(code, &name, &args, &arg_sources, compiled_fns, site)?
        {
            self.stack.push(autothread_result);
            // Slice F: the threaded eigenstate calls may have mutated captured-outer
            // variables (`sub j($x) { $count++ }`); write their accumulated final
            // env values through to this caller's local slots so they stay coherent
            // without the reverse `sync_locals_from_env` pull.
            self.apply_pending_rw_writeback(code);
            return Ok(());
        }

        // A bareword call to a core type's name is that type's COERCION, and a
        // same-named user sub does not shadow it. Rakudo parses `Int('42')` as
        // the coercer even with `sub Int(Str $s) {...}` in scope; only the
        // `&`-sigiled `&Int('42')` reaches the sub — and that spelling compiles
        // to `CallOnCodeVar`, a different opcode, so gating the bareword funnel
        // here reproduces exactly rakudo's split. This must sit ahead of every
        // user-sub resolution path below; the name-keyed light-call caches
        // above can never hold one of these names because they are only
        // populated further down, past this gate.
        if Self::name_is_core_type_coercer(&name) && !args.is_empty() {
            // The coercers read their argument's elements directly, so a
            // still-deferred `.map`/`.grep` Seq must be pulled first (the
            // same ADR-0058 guard `try_native_function` applies); otherwise
            // `Bag(@rows.map({ ... }))` sees the empty seed.
            self.reify_map_grep_seq_args(&args)?;
            let result = self.vm_call_function_at(&name, args, site)?;
            self.stack.push(result);
            return Ok(());
        }

        // A custom EXPORT hook may install an &-sigiled routine that has no
        // package routine under the same bare name. Dispatch that lexical
        // callable before the registry's unknown-function path; ordinary
        // exports such as JSON::Tiny's from-json retain the normal dispatch
        // precedence because they do have a registered package routine.
        if let Some(callable) = self.export_hook_callable(&name, name_sym, code) {
            let mut args = args;
            self.box_rw_args_for_callable(code, &callable, &mut args, &arg_sources);
            let result =
                self.call_lexical_callable_with_sources(callable, args, &arg_sources, None)?;
            // A raw/rw parameter binds the caller's container under its source
            // name; drain that into the caller's slot, as the wrap-chain path
            // below does, so the slot holds the cell its env names.
            self.apply_pending_rw_writeback(code);
            self.stack.push(result);
            return Ok(());
        }

        // Check wrap chain for named function calls
        if let Some(sub_val) = self.wrapped_sub_for_call_mut(&name) {
            let mut args = args;
            self.box_rw_args_for_callable(code, &sub_val, &mut args, &arg_sources);
            let generation = self.types.registry_write_generation();
            let result = self.vm_call_sub_value(sub_val.clone(), args)?;
            if !call_has_named && !call_has_slip {
                self.note_native_routine_site(code, name_idx, sub_val, generation);
            }
            // Slice F (multi-frame coherence): a wrapper closure (`&f.wrap(-> {
            // $seen = True; callsame })`) mutates a captured caller lexical by name.
            // The closure dispatch recorded it precisely (`pending_*_writeback`);
            // drain it so the caller's slot refreshes without the blanket env→locals
            // pull (env_dirty-removal substrate). The blanket reconcile stays as the
            // fallback (no-op under the substrate harness).
            self.apply_pending_rw_writeback(code);
            self.stack.push(result);
            return Ok(());
        }

        // Lexical `&name` binding (e.g. from `sub callit(&foo) { foo(1) }`)
        // takes precedence over package-level compiled subs. Dispatch
        // Interpreter-natively via `vm_call_on_value` (same as the pure-lexical case in
        // `dispatch_func_call_inner`, Track A): `call_compiled_closure` roots
        // the closure frame at the live caller env (scoped_child) so dynamic
        // vars (`my $*ERR` in the caller) stay visible, and first-class
        // instance cells make mutating methods on caller-held instances visible
        // across frames. The override value is always a `Sub` value
        // (`env_callable_is_lexical_override`), so this never reaches the
        // interpreter terminal.
        if let Some(callable) = lexical_override {
            let mut args = args;
            self.box_rw_args_for_callable(code, &callable, &mut args, &arg_sources);
            let result = self.call_lexical_callable_with_sources(
                callable,
                args,
                &arg_sources,
                Some(compiled_fns),
            )?;
            self.stack.push(result);
            return Ok(());
        }
        // `RunAssignedCall` made the call already: only the store is left.
        if let Some((call, value)) = super::vm_assign_call_on_value::made_call(&name, &args) {
            let arity = match name == crate::lvalue_call::ASSIGN_METHOD {
                true => args.len(),
                false => 0,
            };
            let result = self.answering_container(arity, |vm| {
                loan_env!(vm, store_into_assigned_call(call, value))
            })?;
            self.apply_pending_rw_writeback(code);
            self.stack.push(result);
            return Ok(());
        }
        // Slice F (env<->locals coherence, docs/env-locals-coherence.md): the
        // lvalue-method writeback builtins (`$p.value = X` / `.value--`,
        // `@a.head = v`, `%h.AT-KEY(k) = v`, `@a.first(...) = v`, ...) mutate
        // their target variable in `env` *by name* (`self.env.insert(var, ...)`)
        // and rely on the reverse pull to refresh the caller's local slot. The
        // target variable name is the 5th argument. Capture it so we can write
        // the new env value straight through to the local slot after dispatch,
        // keeping locals coherent without depending on the `env_dirty` backstop.
        let lvalue_writeback_target = Self::lvalue_writeback_arg_index(&name, args.len())
            .and_then(|i| args.get(i))
            .map(|v| v.to_string_value())
            .filter(|s| !s.is_empty());
        // #11275: a target that is a compunit lexical this routine captured
        // must be written back through that cell, not into whatever the
        // caller-rooted env holds under the same name. Bound before the raw-invocant
        // box below, which resolves the invocant's container by the same name.
        let unit_redirect = lvalue_writeback_target
            .as_deref()
            .and_then(|t| self.begin_lvalue_unit_redirect(code, t));
        // ADR-0067 slice 3a: a routine hands back the container it was given,
        // and the invocant is parameter zero. When the callee binds its invocant
        // raw (`.snitch`, `method m(\S:) is raw`), box the caller's location into
        // a container here — this is the only site where the frame's `code`
        // (needed for slot resolution) and the invocant value are both in hand.
        let args = if name == crate::lvalue_call::ASSIGN_METHOD {
            let mut args = args;
            self.box_raw_lvalue_invocant(code, &mut args);
            args
        } else if name == crate::lvalue_call::ASSIGN_NAMED_SUB && args.len() >= 5 {
            // The same for the routine spelling (`substr-rw($v, ...) = x`):
            // the first argument binds `$v`'s container (ADR-19693 D1).
            let mut args = args;
            self.box_named_sub_lvalue_target(code, &mut args);
            args
        } else {
            args
        };
        // Slice 2e (`docs/scalar-array-sharing.md`, #9041): `$obj.w = %src`
        // stores into a `$` attribute BY REFERENCE. The value argument's
        // compile-time source name is only known here, so keep what the
        // post-store share needs (`share_scalar_attr_store_with_source`).
        let attr_share = if name == crate::lvalue_call::ASSIGN_METHOD
            && let Some(crate::lvalue_call_values::ValueLvalueCall::AssignMethod(call)) =
                crate::lvalue_call_values::classify_values(&name, &args)
            && let Some(Some(source)) = arg_sources
                .as_ref()
                .and_then(|s| s.get(crate::lvalue_call::ASSIGN_METHOD_VALUE_ARG_INDEX))
            && (source.starts_with('@') || source.starts_with('%'))
        {
            Some((
                source.clone(),
                [
                    call.invocant.clone(),
                    call.method.clone(),
                    call.method_args.clone(),
                    call.value.clone(),
                ],
            ))
        } else {
            None
        };
        let package_index_lvalue = matches!(
            name.as_ref(),
            crate::lvalue_call::INDEX_ASSIGN_METHOD | crate::lvalue_call::INDEX_ASSIGN_METHOD_POS
        ) && matches!(
            crate::lvalue_call_values::classify_values(&name, &args),
            Some(crate::lvalue_call_values::ValueLvalueCall::IndexAssignMethod(call))
                if matches!(call.invocant.view(), ValueView::Package(_))
        );
        // Snapshot the target's CURRENT env value so the writeback below can tell
        // whether the lvalue builtin actually changed it. Some lvalue methods do
        // NOT write `env[target]` at all (`Failure.handled = True` only flips a
        // global registry keyed by the instance id; the instance in the slot is
        // untouched). Under the `(B)` per-store env-write gate a preceding
        // `my $f = Failure.new` leaves `env<f>` at its `Any` decl seed, so an
        // unconditional pull would clobber the live instance slot with that stale
        // `Any`.
        let lvalue_writeback_pre = lvalue_writeback_target
            .as_ref()
            .map(|t| self.env().get(t).cloned());
        // Whether this call may teach its site the native route (#18028):
        // nothing bound at run time stood in the way of the ladder.
        let native_site_generation = (!skip_name_caches
            && call_me_override.is_none()
            && lvalue_writeback_target.is_none()
            && attr_share.is_none()
            && !package_index_lvalue)
            .then(|| {
                self.caches.native_arm_answered = None;
                self.types.registry_write_generation()
            });
        let dispatched = self.dispatch_func_call_inner(
            code,
            &name,
            name_sym,
            args,
            arg_sources,
            call_has_named,
            call_me_override,
            compiled_fns,
            trir_args.as_deref(),
            site,
        );
        self.end_lvalue_unit_redirect(unit_redirect);
        if let Some(generation) = native_site_generation
            && dispatched.is_ok()
        {
            self.note_native_call_site(code, name_idx, name_sym, generation);
        }
        let result = match dispatched {
            Ok(v) => {
                if let Some((source, share_args)) = attr_share {
                    let [invocant, method, method_args, value] = &share_args;
                    self.share_scalar_attr_store_with_source(
                        code,
                        invocant,
                        method,
                        method_args,
                        value,
                        &source,
                    );
                }
                v
            }
            Err(e) => {
                // Slice F (exception-escape coherence): an exceptional exit still
                // ran the callee's UNDO/LEAVE phasers, which can mutate a
                // captured-outer variable. Drain those recorded writes to the
                // caller's local slots before propagating the error.
                self.apply_pending_rw_writeback(code);
                return Err(e);
            }
        };
        if let Some(target) = lvalue_writeback_target
            && let Some(slot) = self.find_local_slot(code, &target)
            // Mirror the reverse pull's invariant: never clobber a live
            // `HashEntryRef` binding slot with a plain env copy.
            && !matches!(self.locals[slot].view(), ValueView::HashEntryRef { .. })
            && let Some(val) = self.env().get(&target).cloned()
            // Only apply when the lvalue builtin genuinely changed `env[target]`
            // during the call (see the snapshot above). Gate OFF this is
            // byte-identical: env tracks the slot, so a builtin that writes
            // `env[target]` always leaves `prev != val`, and one that does not
            // leaves `prev == val == the live slot value` (a no-op pull anyway).
            && (package_index_lvalue
                || match lvalue_writeback_pre {
                    Some(Some(ref prev)) => {
                        !crate::vm::vm_method_dispatch::cheaply_unchanged(prev, &val)
                    }
                    _ => true,
                })
        {
            self.locals[slot] = val;
        }
        // Slice F: write any `is rw` parameter writeback through to the caller's
        // local slot (see `apply_pending_rw_writeback`).
        self.apply_pending_rw_writeback(code);
        self.stack.push(result);
        // env_dirty is now managed inside dispatch_func_call_inner: the
        // interpreter / native fallback branches set it (they mutate env by
        // name), while the compiled fast paths (positional_light / light /
        // named) rely on their own scoped-overlay merge to signal env_dirty
        // only when a captured-outer write actually happened. This stops a pure
        // compiled call (e.g. `fib`) from forcing a redundant locals pull per
        // call.
        Ok(())
    }

    /// The `CallOnValue` at `ip` of `code`. Written `$x.$code`, it runs in a
    /// dispatcher with nothing to defer to.
    // Cost: O(a) plus the callee's body, a = arguments.
    pub(super) fn exec_call_on_value_op(
        &mut self,
        (code, ip): (&CompiledCode, usize),
        arity: u32,
        arg_sources_idx: Option<u32>,
        bare_args: bool,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let hidden = code
            .is_receiver_call(ip)
            .then(|| self.dispatch.enter_method_call());
        let result =
            self.call_value_on_stack(code, arity, arg_sources_idx, bare_args, compiled_fns);
        if let Some(hidden) = hidden {
            self.dispatch.leave_method_call(hidden);
        }
        result
    }

    /// Calls the code value below its `arity` arguments on the stack.
    // Cost: O(a) plus the callee's body, a = arguments.
    fn call_value_on_stack(
        &mut self,
        code: &CompiledCode,
        arity: u32,
        arg_sources_idx: Option<u32>,
        bare_args: bool,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        crate::vm::vm_stats::record_function_dispatch();
        // Read before anything below can make another call.
        let bare_slurpy = self.dispatch.call_site_bare_args;
        let arity = arity as usize;
        if self.stack.len() < arity + 1 {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in CallOnValue",
            ));
        }
        let start = self.stack.len() - arity;
        let mut natives = crate::opcode::NativeArgs::new();
        // A variable bound to a missing element reaches a raw/rw parameter as
        // its entry token, not as the element's current value (#18186).
        if arg_sources_idx.is_some()
            && let Some((sources, has_slip)) = self.decode_arg_sources_shared(code, arg_sources_idx)
        {
            // A `|EXPR` argument moves the positions of the ones after it.
            if !has_slip {
                natives.extend_from_slice(sources.natives());
            }
            let target = self.stack[start - 1].clone();
            self.pass_entry_tokens_to_raw_params(code, &target, start, &sources);
        }
        // A closure body made of pure value ops runs light, straight off the
        // stack (#8335).
        if let Some(result) =
            self.try_value_call_closure_light(code, start, arg_sources_idx, compiled_fns)
        {
            let result = result?;
            self.apply_pending_rw_writeback(code);
            self.stack.push(result);
            return Ok(());
        }
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // ADR-0054 S2: spread only the `|EXPR` positions, decided by
        // call-site syntax rather than a value's runtime Slip-shape.
        let decoded_sources = self.decode_arg_sources(code, arg_sources_idx);
        let (args, arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax(
            code,
            raw_args,
            arg_sources_idx,
            decoded_sources,
        );
        let target = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in CallOnValue target".to_string())
        })?;

        // Resolve slot refs to their underlying values before dispatch. A
        // Scalar container is invoked through what it holds: a `:p` pair's
        // value is bound to the element's container, so
        // `(%h<f>:p).value.(...)` -- String::Utils' `UNIT::{"&$_"}:p` export
        // map -- reaches here as the cell, not the Sub.
        let target = match target.view() {
            ValueView::HashEntryRef { .. } => target.hash_entry_read(),
            ValueView::ContainerRef(_) => target.into_deref(),
            _ => target,
        };
        // A variable bound to a `Proxy` is invoked through what its FETCH
        // answers (Self::Recursion keeps `&_`'s routine in one).
        let target = if target.is_proxy_value() {
            loan_env!(self, auto_fetch_proxy(&target))?
        } else {
            target
        };

        // Upgrade WeakSub (e.g., &?BLOCK) to strong Sub before dispatch
        let target = if let ValueView::WeakSub(weak) = target.view() {
            match weak.upgrade() {
                Some(strong) => Value::sub_value(strong),
                None => Value::NIL,
            }
        } else {
            target
        };

        // A plain `sub`/`method` decontainerizes its return, so a `Proxy` it
        // produced is FETCHed here; `is raw` / `is rw` and every non-Routine
        // block hand the container back untouched (#7748).
        let sub_is_rw = if let ValueView::Sub(data) = target.view() {
            data.fetches_returned_proxy()
        } else {
            false
        };
        let site = super::vm_closure_dispatch::TopicArgSite {
            bare: bare_args,
            bare_slurpy,
            source: Self::topic_alias_source(&args, arg_sources.as_ref()),
            value_decides: Self::topic_value_decides(&args, arg_sources.as_ref(), |name| {
                self.sigilless_denotes_scalar_container(code, name)
            }),
            written_call: true,
        };
        let (mut args, mut arg_sources) = (args, arg_sources);
        self.tag_captured_arguments_of_family(code, &target, &mut args, arg_sources.as_deref());
        self.pass_containers_to_method_value(code, &target, &mut args, &mut arg_sources);
        self.dispatch.set_pending_call_arg_sources(arg_sources);
        if !natives.is_empty() {
            // A method object has taken the names over, not what is native.
            let sources = self
                .dispatch
                .call_arg_sources
                .get_or_insert_with(|| crate::opcode::ArgSourceNames::shared(Vec::new()));
            std::sync::Arc::make_mut(sources).tell_natives(natives);
        }
        let result = self.vm_call_on_value_at(target, args, Some(compiled_fns), site);
        self.dispatch.set_pending_call_arg_sources(None);
        let result = result?;
        let result = loan_env!(self, maybe_fetch_rw_proxy(result, sub_is_rw))?;
        self.apply_pending_rw_writeback(code);
        self.stack.push(result);
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_call_on_code_var_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        arg_sources_idx: Option<u32>,
        call: CodeVarSite,
        binding: CodeVarBinding,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        if crate::vm::vm_value_helpers::const_str(code, name_idx).starts_with('!') {
            self.refuse_type_object_attribute(code.const_sym(name_idx))?;
        }
        // The enclosing scope's routine an `EVAL`'s unit finds in its env,
        // looked up once for every question below.
        let name_sym = code.const_sym(name_idx);
        // (A binding that arrives `Bound` is an import's, not that routine.)
        let is_import = matches!(binding, CodeVarBinding::Bound(_));
        let binding = match binding {
            CodeVarBinding::ByName
                if let Some(sub) = self.enclosing_lexsub_binding(code, name_sym) =>
            {
                CodeVarBinding::Bound(sub)
            }
            // The routine in scope hides the one the code holds.
            CodeVarBinding::Local(OpCode::NO_CODE_SLOT) => self
                .own_declared_routine(code, name_idx)
                .or_else(|| {
                    let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
                    self.routine_past_variable(name)
                })
                .map_or(CodeVarBinding::ByName, CodeVarBinding::Bound),
            other => other,
        };
        // A block's `multi` called through the closure's binding while its
        // family is the live by-name one: the `CallFunc` path, with its
        // call-site caches, dispatches exactly that candidate set.
        // So does a routine of the program scope that its name still reaches.
        if matches!(binding, CodeVarBinding::Upvalue(index)
            if self.family_dispatcher_is_current(code, name_idx, index))
            || (!is_import && self.lexsub_binding_is_the_named_routine(code, name_idx, &binding))
        {
            self.tag_captured_stack_arguments(code, arity as usize, arg_sources_idx);
            let static_arg_types = call
                .static_arg_types
                .with_bare_args(self.dispatch.call_site_bare_args);
            return self.exec_call_func_op(
                code,
                name_idx,
                arity,
                arg_sources_idx,
                crate::vm::vm_call_helpers::native_args_mask(code, arg_sources_idx),
                static_arg_types,
                compiled_fns,
            );
        }
        crate::vm::vm_stats::record_function_dispatch();
        // Read before anything below can make another call.
        let bare_slurpy = self.dispatch.call_site_bare_args;
        if let CodeVarBinding::Local(slot) = binding
            && arity == 2
            && arg_sources_idx.is_none()
            && let Some(done) = self.code_var_local_plain_infix(slot)
        {
            done?;
            self.apply_pending_rw_writeback(code);
            return Ok(());
        }
        // `&!f(...)`: the private code attribute of `self`, read from its own
        // storage slot so a same-named `$!f` cannot answer for it (#17272).
        let mut own_attribute = false;
        let binding = match binding {
            CodeVarBinding::ByName
                if let Some(callable) = self.own_code_attribute(code, name_idx) =>
            {
                own_attribute = true;
                CodeVarBinding::Bound(callable)
            }
            other => other,
        };
        if let Some(done) = self.code_var_light_routine(
            code,
            (&binding, own_attribute),
            (name_idx, arg_sources_idx),
            (arity, call.static_arg_types),
            compiled_fns,
        ) {
            return done;
        }
        // `&cas(...)`, `&atomic-fetch(...)`: a setting routine's compiled `Sub`
        // (ADR-20164), unless the program declares the name itself.
        let binding = match binding {
            CodeVarBinding::ByName => {
                match self
                    .setting_sub_code_var(crate::vm::vm_value_helpers::const_str(code, name_idx))?
                {
                    Some(sub) => CodeVarBinding::Bound(sub),
                    None => CodeVarBinding::ByName,
                }
            }
            other => other,
        };
        // An imported routine a trait composed a CALL-ME role into is called
        // through that role, as its code object is (ADR-11827).
        // A wrapped one runs its wrap chain, which lives on the routine's cell
        // (ADR-20889 W1): it is called as its code object, which carries the
        // cell (Terminal::ANSIColor's `&color.wrap`, #21437).
        let binding = match binding {
            CodeVarBinding::Routine(def) => match self.call_me_view_of_def(&def) {
                Some(current) => CodeVarBinding::Bound(current),
                None if def.routine_cell().has_wrappers() => {
                    CodeVarBinding::Bound(self.sub_value_from_function_def((*def).clone()))
                }
                None => CodeVarBinding::Routine(def),
            },
            other => other,
        };
        if let CodeVarBinding::Routine(def) = &binding
            && self.try_lex_import_light_call(
                code,
                def,
                name_idx,
                arity as usize,
                arg_sources_idx,
                compiled_fns,
            )?
        {
            return Ok(());
        }
        // The callsite name as a string constant, beside its pre-interned
        // `const_syms` entry above: the dispatch below wants both, and
        // re-interning the same constant per call is what #7766 is about.
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        let arity = arity as usize;
        if self.stack.len() < arity {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in CallOnCodeVar",
            ));
        }
        let start = self.stack.len() - arity;
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // ADR-0054 S2: spread only the `|EXPR` positions, decided by
        // call-site syntax rather than a value's runtime Slip-shape.
        let decoded_sources = self.decode_arg_sources_shared(code, arg_sources_idx);
        let (args, arg_sources) = crate::vm::vm_call_helpers::spread_call_args_by_syntax_shared(
            code,
            raw_args,
            arg_sources_idx,
            decoded_sources,
        );
        let (mut args, callsite_line) = self.sanitize_call_args_owned(args);
        // `sanitize_call_args_owned` may drop a synthetic callsite-line
        // marker pair, shortening `args` by one relative to the just-aligned
        // `arg_sources` -- re-check length here (mirrors the pre-ADR-0054
        // guard) rather than in `spread_call_args_by_syntax`, which aligns
        // against the pre-sanitize argument list.
        let mut arg_sources = if arg_sources.as_ref().is_some_and(|s| s.len() != args.len()) {
            None
        } else {
            arg_sources
        };
        loan_env!(self, set_pending_callsite_line(callsite_line));
        // resolve_code_var handles pseudo-package stripping internally
        // A routine's free `&name` is the binding visible at its declaration,
        // not a same-named `my &name` in the CALLER's env (#10483).
        // `&!attr()` names the INVOCANT's attribute. When this frame holds no
        // slot for it, the by-name env lookup below would find the CALLER's
        // same-named private attribute (`$!index` of an unrelated class whose
        // method is up the call chain), so ask `self` first.
        if let CodeVarBinding::Routine(def) = &binding {
            self.dispatch
                .set_pending_call_arg_sources_shared(arg_sources);
            let result = self.call_lexical_import_routine(def, args, compiled_fns);
            self.dispatch.set_pending_call_arg_sources(None);
            // A routine that returns a container (`is rw`) hands its Proxy on
            // un-fetched, as a by-name call does.
            let fetch = !Self::routine_is_rw_capable(def);
            let result = loan_env!(self, maybe_fetch_rw_proxy(result?, fetch))?;
            self.apply_pending_rw_writeback(code);
            self.stack.push(result);
            return Ok(());
        }
        // A closure's read-only free `&name` is its captured binding: read it
        // by upvalue index rather than resolving the name through the running
        // frame's env chain (see `OpCode::CallOnCodeVar::upvalue`).
        let captured = match binding {
            CodeVarBinding::ByName | CodeVarBinding::Routine(_) => None,
            CodeVarBinding::Local(slot) => self
                .locals
                .get(slot as usize)
                .map(|v| v.clone().into_deref())
                .filter(|v| !v.is_nil()),
            CodeVarBinding::Upvalue(index) => self.code_var_upvalue(code, index, name_idx),
            CodeVarBinding::Bound(value) | CodeVarBinding::Held(value) => Some(value),
        };
        // Only asked when nothing above answered: a `&!f` already read from
        // its attribute cell arrives as `Bound`.
        let own_private_attr = if captured.is_none()
            && name.starts_with('!')
            && code.local_slots_of(name_sym).is_empty()
            && code
                .local_slots_of(crate::runtime::dispatch_key::amp_sym(name_sym))
                .is_empty()
        {
            self.self_private_code_attr(&name).filter(|v| !v.is_nil())
        } else {
            None
        };
        let mut target = match captured.or(own_private_attr) {
            Some(v) => v,
            None => match self.declared_scope_amp_var_for(code, &name, name_sym) {
                Some(v) => v,
                None => self.resolve_amp_var_for(code, &name, name_sym),
            },
        };
        // A `&`-sigil binding may live only in this frame's LOCAL SLOT, never in
        // env — that is how a `&`-sigil named parameter binds (`sub f(:&cb)`,
        // see `news/2026-08/named-callable-parameter-binds.md`). `&cb()` in such
        // a body therefore answered "Unknown function: cb" while `&cb.defined`
        // worked, because only the env was consulted.
        if target.is_nil()
            && let Some(&slot) = code
                .local_slots_of(crate::runtime::dispatch_key::amp_sym(name_sym))
                .first()
            && let Some(val) = self.locals.get(slot as usize)
            && !val.is_nil()
        {
            // Read through a shared cell (ADR-0055 §7.3) before dispatch.
            target = val.clone().into_deref();
        }
        // An imported CODE variable survives its compunit's `env` entry only in
        // `module_scope_lexicals` -- the same lookup the bare-call path needs
        // (see `lexical_amp_var_callable`), for `&f()` written in a routine of
        // the importing compunit.
        if target.is_nil()
            && !crate::qualified::is_qualified(code.const_sym(name_idx))
            && let Some(found) = self.module_scope_lexical(&format!("&{name}"))
        {
            target = found.into_deref();
        }
        // Fallback for fast-path method dispatch (skip_env_setup=true):
        // &!attr is not set in env, so read directly from self's instance
        // attributes when available.
        if target.is_nil()
            && let Some(attr_val) = self.self_private_code_attr(&name)
        {
            target = attr_val;
        }
        // `&*name()` with no `&*name` in the dynamic scope (nor a
        // `PROCESS::<&name>`) is X::Dynamic::NotFound, not a by-name routine
        // call: no routine has a `*`-prefixed name (#13705).
        if target.is_nil()
            && name.starts_with('*')
            && !crate::runtime::utils::is_builtin_dynamic_var(&name)
        {
            return Err(crate::runtime::utils::dynamic_not_found_error(&format!(
                "&{name}"
            )));
        }
        let mut fetch_tail = true;
        let result = if !target.is_nil() {
            // A family dispatcher hands on the container one of its `is rw`
            // candidates returns. Asked once: both decisions below need it.
            let container_dispatcher = matches!(target.view(),
                ValueView::Sub(data) if dispatcher_has_container_candidate(&data));
            // A family's candidates bind what a Proxy argument FETCHes, as in
            // a call by name; a single routine's own binder decides.
            if args
                .iter()
                .any(|a| crate::vm::vm_call_helpers::bound_proxy(a).is_some())
                && let ValueView::Sub(data) = target.view()
                && let Some(candidates) = dispatcher_candidates(&data)
            {
                args = self.auto_fetch_proxy_args_for_candidates(&candidates, args)?;
            }
            let sub_is_rw = if let ValueView::Sub(data) = target.view() {
                data.fetches_returned_proxy() && !container_dispatcher
            } else {
                false
            };
            self.tag_captured_arguments_of_family(
                code,
                &target,
                &mut args,
                arg_sources.as_deref().map(|sources| sources.as_slice()),
            );
            self.pass_containers_to_method_object(code, &target, &mut args, &mut arg_sources);
            let site = super::vm_closure_dispatch::TopicArgSite {
                bare: call.bare_args,
                bare_slurpy,
                source: Self::topic_alias_source(
                    &args,
                    arg_sources.as_deref().map(|sources| &**sources),
                ),
                value_decides: Self::topic_value_decides(
                    &args,
                    arg_sources.as_deref().map(|sources| &**sources),
                    |name| self.sigilless_denotes_scalar_container(code, name),
                ),
                written_call: true,
            };
            self.dispatch
                .set_pending_call_arg_sources_shared(arg_sources);
            let names_routine = code.lexsub_refs.contains(&name_sym);
            let result = match self.activation_routine_of(&target, names_routine) {
                // A block-declared routine's code object (#13049).
                Some((data, cf)) => self.call_activation_routine(
                    (&data, &cf),
                    args,
                    name_sym,
                    compiled_fns,
                    &CallSite::with_static(StaticCallSite::of(code, call.static_arg_types)),
                ),
                None => self.vm_call_on_value_at(target, args, Some(compiled_fns), site),
            };
            self.dispatch.set_pending_call_arg_sources(None);
            let result = result?;
            // The final fetch below must not undo this one: a routine that
            // returns a container keeps it.
            fetch_tail = sub_is_rw;
            loan_env!(self, maybe_fetch_rw_proxy(result, sub_is_rw))?
        } else if let Some(native_result) = self.try_native_function(name_sym, &mut args, 0) {
            native_result?
        } else if !self.has_proto_cached(&name)
            && let Some(cf) = self.find_compiled_function(compiled_fns, &name, name_sym, &args)
        {
            let cf_auto_fetch = cf.fetches_returned_proxy();
            let pkg_sym = self.current_package_sym();
            self.dispatch.discard_pending_call_arg_sources();
            let result = self.call_compiled_function_named(
                cf,
                args,
                compiled_fns,
                pkg_sym,
                name_sym,
                &CallSite::none().with_arg_sources(arg_sources),
            );
            self.dispatch.set_pending_call_arg_sources(None);
            let result = result?;
            fetch_tail = cf_auto_fetch;
            loan_env!(self, maybe_fetch_rw_proxy(result, cf_auto_fetch))?
        } else {
            // Sync Interpreter locals to env before spawning threads so closures capture them
            if name == "start" {
                self.sync_env_from_locals_needed(code);
            }
            self.dispatch
                .set_pending_call_arg_sources_shared(arg_sources);
            let result = self.call_function_compiled_first(&name, args, compiled_fns);
            self.dispatch.set_pending_call_arg_sources(None);
            result?
        };
        let result = loan_env!(self, maybe_fetch_rw_proxy(result, fetch_tail))?;
        self.apply_pending_rw_writeback(code);
        self.stack.push(result);
        Ok(())
    }

    /// Inner dispatch for function calls. Handles CALL-ME override, compiled functions,
    /// native functions, and interpreter fallback. Returns the result value.
    ///
    /// `name_sym` is the callsite name's pre-interned `Symbol`; both callers
    /// already hold it (one via `CompiledCode::const_sym`, the other interning
    /// it once itself on its own rare junction-autothreading path), so this no
    /// longer re-hashes its own name on entry ([#8690](https://github.com/tokuhirom/mutsu/issues/8690)).
    #[allow(clippy::too_many_arguments)]
    pub(super) fn dispatch_func_call_inner(
        &mut self,
        code: &CompiledCode,
        name: &str,
        name_sym: Symbol,
        mut args: Vec<Value>,
        arg_sources: Option<Vec<Option<String>>>,
        call_has_named: bool,
        call_me_override: Option<Value>,
        compiled_fns: &CompiledFns,
        trir_args: Option<&[Value]>,
        site: &CallSite,
    ) -> Result<Value, RuntimeError> {
        // A trait may have composed a role with CALL-ME onto the routine a
        // call names. The composition lives in the routine's identity cell
        // (ADR-11827), not in an env `&name` binding -- a module's binding
        // does not outlive its load (#12907) -- so consult the cell of the
        // routine the name resolves to before taking the ordinary
        // compiled-function path. A multi's candidates are left to dispatch.
        let composed_def =
            if call_me_override.is_none() && crate::value::RoutineCell::any_composed() {
                if crate::qualified::is_qualified(name_sym)
                    || !self.has_multi_candidates_cached_sym(name_sym)
                {
                    self.resolve_function(name)
                } else {
                    None
                }
            } else {
                None
            };
        if let Some(def) = composed_def
            && let Some(current) = self.call_me_view_of_def(&def)
        {
            return self.vm_call_on_value(current, args, Some(compiled_fns));
        }

        // `f(...) = v` where `f` is a LEXICAL code variable rather than a
        // declared sub (`my &nextone := nextcallee; nextone(self,$key) = $v`).
        // The parser rewrites the assignment into
        // `__mutsu_assign_named_sub_lvalue("f", [args], value)`, whose runtime
        // half resolves the name against declared routines and `env` only — it
        // cannot see a `&`-sigil lexical living in this frame's slots. Resolve
        // it here, the same way an ordinary call to `f(...)` does a few hundred
        // lines above, and hand the callable form the value.
        if name == crate::lvalue_call::ASSIGN_NAMED_SUB
            && let Some(crate::lvalue_call_values::ValueLvalueCall::AssignNamedSub(call)) =
                crate::lvalue_call_values::classify_values(name, &args)
            && let Some(callee) = call.routine.as_str()
            && let Some(callable) = self.assigned_code_variable(code, callee)
        {
            let call_args = Self::sub_call_args_from_value(Some(call.call_args));
            let value = call.last.clone();
            let result = loan_env!(
                self,
                assign_callable_lvalue_with_values(callable, call_args, value)
            )?;
            self.apply_pending_rw_writeback(code);
            return Ok(result);
        }
        if name == "__PROTO_DISPATCH__" {
            // `{*}` (ledger §D): the parser emits this call for the onlystar
            // term wherever it is written (#10746). Resolve and run
            // the winning multi candidate VM-natively (compiled bytecode) instead
            // of bouncing through interpreter `call_proto_dispatch` + `run_block`.
            return self.vm_call_proto_dispatch(code, compiled_fns, site);
        }
        // A name that can only end at the interpreter terminal (the subscript
        // adverb builtin, an unshadowed `callwith`/`callsame`/...) skips the
        // ladder (`vm_call_terminal_front`).
        let mut arg_sources = arg_sources;
        if call_me_override.is_none()
            && let Some(result) = self.try_terminal_only_call(
                code,
                (name, name_sym),
                &mut args,
                &mut arg_sources,
                site,
            )
        {
            return result;
        }
        // Shared from here on: every arm below hands the names to the binder
        // (`set_pending_call_arg_sources_shared`), which used to copy the
        // vector and every name in it once per call.
        let arg_sources: Option<std::sync::Arc<crate::opcode::ArgSourceNames>> =
            arg_sources.map(crate::opcode::ArgSourceNames::shared);
        if let Some(callable) = call_me_override {
            let result = self.call_protocol_method(callable, crate::sym!("CALL-ME"), args);
            let result = result?;
            loan_env!(self, maybe_fetch_rw_proxy(result, true))
        } else {
            self.dispatch
                .set_pending_call_arg_sources_shared(arg_sources.clone());
            // The multi winner this resolves on the way, so the multi branch
            // below does not resolve the identical call a second time (#7573).
            let mut multi_def_memo: Option<Arc<crate::ast::FunctionDef>> = None;
            // How the memoised resolution ended without a winner, so that the
            // call is not resolved again below (#20035).
            let mut multi_def_failed: Option<crate::runtime::fallback_prefailed::NoWinner> = None;
            // A lexical block called from the tail of an `is rw` routine must
            // retain the container it returns: the ordinary function cache
            // must not turn that indirect call into a positional-light
            // routine call.
            let lexical_rw_callable = self.in_lvalue_assignment
                && self
                    .lexical_amp_var_callable(Some(code), name)
                    .is_some_and(|callable| {
                        matches!(
                            callable.view(),
                            ValueView::Sub(data) if data.returns_container()
                        )
                    });
            let compiled = if !self.has_proto_cached_sym(name, name_sym) && !lexical_rw_callable {
                self.find_compiled_function_memo(
                    compiled_fns,
                    (name, name_sym),
                    &args,
                    &mut multi_def_memo,
                    &mut multi_def_failed,
                    site,
                )
            } else {
                None
            };
            self.dispatch.set_pending_call_arg_sources(None);
            if let Some(cf) = compiled {
                // Whether the positional-light path serves this call. Decided
                // before the TRIR attempt below: a TRIR routine that completes
                // returns from here, and the name-keyed cache entry must exist
                // by then or every later call re-resolves the name through
                // this general path instead of reaching the cached dispatch,
                // which tries TRIR itself first (#17441).
                let positional_light = !call_has_named
                    && !self.has_multi_candidates_cached_sym(name_sym)
                    && self.is_positional_light_call_eligible_where(
                        cf,
                        name,
                        Self::positional_light_argc(&args),
                        &args,
                        Some(code),
                        super::vm_call_eligibility::LightBindTrust::OnlyRoutine,
                    )
                    && !loan_env!(self, routine_is_test_assertion_by_name(name, &args))
                    && !self.routine_is_wrapped_mut(name);
                if positional_light {
                    let cur_pkg_sym = self.current_package_sym();
                    if self
                        .caches
                        .pos_light_call_cache
                        .get(self.caches.fn_resolve_gen, &(name_sym, cur_pkg_sym))
                        .is_none()
                    {
                        let mut found: Option<Symbol> = None;
                        for (key, func) in compiled_fns.iter() {
                            if std::ptr::eq(func, cf) {
                                found = Some(*key);
                                break;
                            }
                        }
                        if let Some(key) = found {
                            self.pos_light_cache_insert(
                                name_sym,
                                cur_pkg_sym,
                                crate::runtime::PosLightTarget::Compiled {
                                    key,
                                    fingerprint: cf.fingerprint,
                                },
                            );
                        }
                    }
                }
                // ADR-0110 / ADR-0112: a TRIR routine runs its chunk on the
                // call that resolved it too, not only on later resolution-
                // cache hits (see `trir/entry_values.rs`). Same admissions as
                // the hit path in `exec_call_func_op`; a multi name is left
                // to the dispatch below, as the name-keyed caches leave it.
                if let Some(raw) = trir_args
                    && cf.trir.is_some()
                    && !self.has_multi_candidates_cached_sym(name_sym)
                    && !self.nominal_params_unwarmed(cf)
                    && let Some(result) =
                        self.try_call_trir_values(cf, raw, Some(code), compiled_fns, false)
                {
                    let result = result?;
                    self.drain_and_reconcile_after_cached_call(code);
                    return Ok(result);
                }
                // Try positional light call path first (ultra-fast, no env clone).
                // Skip for multi functions since the cache doesn't differentiate by arg types.
                if positional_light {
                    let result = self.call_compiled_function_positional_light(
                        cf,
                        &args,
                        compiled_fns,
                        (name, name_sym),
                        Some(code),
                        site,
                    );
                    let result = result?;
                    return loan_env!(
                        self,
                        maybe_fetch_rw_proxy(result, cf.fetches_returned_proxy())
                    );
                }
                // Try light call path for simple functions in tight loops.
                // This avoids the expensive env clone/restore cycle.
                //
                // Skipped for a multi, exactly as the positional-light path above
                // is: the cache is keyed by NAME, so a second call with different
                // named arguments would reuse the first call's candidate, and the
                // light path pushes neither the multi-dispatch frame nor the
                // samewith context a candidate's `nextsame` needs. Only the
                // `multi f(:x($))` / `multi f(:y($))` shape reached this — a
                // candidate set that shares one positional signature — and until
                // those candidates got distinct compiled-routine keys, resolution
                // could not hand this path a per-candidate body at all
                // (roast/S06-multi/positional-vs-named.t).
                if crate::vm::vm_call_eligibility::is_light_call_eligible(
                    cf,
                    name,
                    super::vm_call_eligibility::LightBindTrust::OnlyRoutine,
                ) && !self.has_multi_candidates_cached_sym(name_sym)
                    && !self.named_light_call_needs_binder(
                        cf,
                        &args,
                        arg_sources.as_deref().map(|sources| sources.as_slice()),
                        Some(code),
                    )
                    && !loan_env!(self, routine_is_test_assertion_by_name(name, &args))
                    && !self.routine_is_wrapped_mut(name)
                {
                    // Populate light-call cache so subsequent calls skip resolution
                    let cur_pkg_sym = self.current_package_sym();
                    let generation = self.caches.fn_resolve_gen;
                    if self
                        .caches
                        .light_call_cache
                        .get(generation, &(name_sym, cur_pkg_sym))
                        .is_none()
                    {
                        // Find the compiled_fns key for this function
                        for (key, func) in compiled_fns.iter() {
                            if std::ptr::eq(func, cf) {
                                self.caches.light_call_cache.insert(
                                    generation,
                                    (name_sym, cur_pkg_sym),
                                    (*key, cf.fingerprint),
                                );
                                break;
                            }
                        }
                    }
                    let mut args = args;
                    self.bind_named_term_args(cf, &mut args, None, Some(code));
                    let result = self.call_compiled_function_light(
                        cf,
                        &args,
                        compiled_fns,
                        name,
                        name_sym,
                        site,
                    );
                    let result = result?;
                    return loan_env!(
                        self,
                        maybe_fetch_rw_proxy(result, cf.fetches_returned_proxy())
                    );
                }
                // A multi's winner is an ordinary compiled routine once it is
                // resolved, so it takes the positional-light bind a plain sub
                // takes whenever its signature and this call qualify; being a
                // multi only adds the dispatch frame `nextsame`/`callsame` and
                // `samewith` read. The name-keyed light caches stay out of it:
                // they would serve this winner to a later call of the same
                // name with different arguments (#10107).
                let where_verified = multi_def_memo.as_deref().is_some_and(|def| {
                    def.param_defs
                        .iter()
                        .any(|pd| pd.where_constraint.is_some())
                });
                if !call_has_named
                    && self.has_multi_candidates_cached_sym(name_sym)
                    && self.is_positional_light_call_eligible_where(
                        cf,
                        name,
                        Self::positional_light_argc(&args),
                        &args,
                        Some(code),
                        if where_verified {
                            super::vm_call_eligibility::LightBindTrust::Wheres
                        } else {
                            super::vm_call_eligibility::LightBindTrust::None
                        },
                    )
                    && !loan_env!(self, routine_is_test_assertion_by_name(name, &args))
                    && !self.routine_is_wrapped_mut(name)
                {
                    self.note_multi_light_call(
                        (name, name_sym),
                        &args,
                        multi_def_memo.as_ref(),
                        cf,
                        compiled_fns,
                        site,
                    );
                    let pushed_dispatch = loan_env!(
                        self,
                        push_multi_dispatch_frame_with_winner_sym(
                            name,
                            name_sym,
                            &args,
                            multi_def_memo.as_deref(),
                            site,
                        )
                    );
                    self.dispatch.push_samewith_context(name, None, None);
                    let result = if where_verified {
                        self.call_compiled_function_positional_light_wheres_run(
                            cf,
                            &args,
                            compiled_fns,
                            (name, name_sym),
                            Some(code),
                            site,
                        )
                    } else {
                        self.call_compiled_function_positional_light(
                            cf,
                            &args,
                            compiled_fns,
                            (name, name_sym),
                            Some(code),
                            site,
                        )
                    };
                    self.dispatch.pop_samewith_context();
                    if pushed_dispatch {
                        self.dispatch.pop_multi_dispatch();
                    }
                    let result = result?;
                    return loan_env!(
                        self,
                        maybe_fetch_rw_proxy(result, cf.fetches_returned_proxy())
                    );
                }
                // A winner whose parameter constraints only the verified bind
                // skips (a subset-typed parameter, ADR-18580 D2): record its
                // family so the next call with these argument types takes the
                // multi light call; this one stays on the generic path.
                if !call_has_named
                    && let Some(def) = multi_def_memo.as_ref()
                    && self.has_multi_candidates_cached_sym(name_sym)
                    && self.is_positional_light_call_eligible_where(
                        cf,
                        name,
                        Self::positional_light_argc(&args),
                        &args,
                        Some(code),
                        super::vm_call_eligibility::LightBindTrust::Constraints,
                    )
                {
                    self.note_multi_plan_light_call(
                        (name, name_sym),
                        &args,
                        def,
                        cf,
                        compiled_fns,
                        site,
                    );
                }
                self.note_multi_named_light_call(
                    (name, name_sym),
                    &args,
                    multi_def_memo.as_ref(),
                    cf,
                    compiled_fns,
                    site,
                );
                self.dispatch.discard_pending_call_arg_sources();
                // Hand over the winner this call already resolved (via
                // `find_compiled_function_memo` above) instead of letting the
                // frame resolve the identical call a second time. For a
                // value-dependent multi -- one whose candidates carry a `where`
                // clause, a subset-typed parameter, or any of the other shapes
                // `func_multi_dispatch_type_cacheable` refuses -- the
                // resolution is NOT cacheable, so a second one re-runs the
                // user's constraint. Rakudo evaluates a `where` once per call;
                // mutsu evaluated it four times, and this is one of them
                // (#8697). `push_multi_dispatch_frame_with_winner_sym` exists
                // for exactly this and says so in its own doc comment.
                let pushed_dispatch = loan_env!(
                    self,
                    push_multi_dispatch_frame_with_winner_sym(
                        name,
                        name_sym,
                        &args,
                        multi_def_memo.as_deref(),
                        site,
                    )
                );
                self.dispatch.push_samewith_context(name, None, None);
                // Use the function's defining package so that lookups inside the
                // function body resolve against the correct namespace.
                let pkg_sym = if let Some(cached_pkg) = self.cached_fn_package(name, args.len()) {
                    Symbol::intern(&cached_pkg)
                } else {
                    // The same reuse as the dispatch frame above (#8697): this
                    // resolved the identical call a THIRD time, purely to read
                    // the winner's declaring package and run its deprecation
                    // check. The memo holds the answer already, and for a
                    // value-dependent multi re-resolving means re-running the
                    // candidates' `where` clauses.
                    let resolved_def = match multi_def_memo.clone() {
                        memoised @ Some(_) => memoised,
                        None => loan_env!(self, resolve_function_with_types(name, &args))
                            .ok()
                            .flatten(),
                    };
                    if let Some(ref def) = resolved_def {
                        let cl = crate::runtime::Interpreter::peek_callsite_line(&args)
                            .or_else(|| self.pending_callsite_line());
                        loan_env!(self, check_deprecation_for_def_with_line(def, cl));
                    }
                    // `def.package` is already a `Symbol`, and the fallback has
                    // the atomic mirror: neither needs the `String` this used to
                    // build purely to satisfy a `&str` parameter (#7766).
                    resolved_def
                        .map(|def| def.package)
                        .unwrap_or_else(|| self.current_package_sym())
                };
                let cf_auto_fetch = cf.fetches_returned_proxy();
                // The remaining half of #8697: `multi_def_memo` holds the
                // winner `find_compiled_function_memo` already resolved a
                // few lines up, and for a value-dependent multi (`where`)
                // that resolution ran the constraint FRESH against these
                // exact `args` -- it is only ever memoised non-cacheably for
                // such a family (`resolve_function_multi_cached_sym`/
                // `func_multi_argkeys_cacheable`: a winning candidate that
                // itself carries a `where` can never be the cached, type-
                // keyed answer). So the positional bind below -- which is
                // about to re-run the identical predicate against the
                // identical value while actually binding the parameter --
                // may trust that verdict instead of asking the user's
                // constraint a second time. Harmless when there is no
                // `where` to skip.
                //
                // `multi_def_memo` is filled by `resolve_function_multi_cached_sym`
                // for EVERY resolved name, multi or not -- gate on
                // `has_multi_candidates_cached_sym` too, or a plain (non-multi)
                // `where`-constrained sub would wrongly skip its ONLY
                // evaluation: a lone sub's resolution never runs candidate
                // matching (there is nothing to disambiguate), so its `where`
                // has not run yet at this point the way a multi's has.
                // Further gated on the winner actually carrying a `where` or
                // a user-subset-typed parameter (#10986): this is not merely
                // an optimisation but a safety property, since it guarantees
                // the positional light-call fast paths above (gated on
                // `pd.where_constraint.is_none()` and a fast nominal type for
                // every param) could never have fired instead and taken the
                // call without the bind this verdict is for.
                let trusted = multi_def_memo.as_deref().is_some_and(|def| {
                    def.param_defs
                        .iter()
                        .any(|pd| self.types.param_runs_constraint_predicate(pd))
                }) && self.has_multi_candidates_cached_sym(name_sym);
                let site = CallSite {
                    arg_sources: Some(arg_sources),
                    skip_constraint_recheck: trusted,
                    ..site.clone()
                };
                let result = self.call_compiled_function_named(
                    cf,
                    args,
                    compiled_fns,
                    pkg_sym,
                    name_sym,
                    &site,
                );
                self.dispatch.set_pending_call_arg_sources(None);
                self.dispatch.pop_samewith_context();
                if pushed_dispatch {
                    self.dispatch.pop_multi_dispatch();
                }
                // Slice 6.3 step 2: no blanket mark. call_compiled_function_named
                // now signals env_dirty precisely — its return merge sets it when a
                // captured-outer / `is rw` writeback (or an `is raw` return) actually
                // wrote a caller-aliasing value. A pure heavy-signature call (default
                // param, return type, where-constraint) no longer forces a per-call
                // O(caller-locals) pull.
                let result = result?;
                loan_env!(self, maybe_fetch_rw_proxy(result, cf_auto_fetch))
            } else {
                // Interpreter / native fallback paths route through the
                // tree-walking interpreter, which can mutate the shared env by
                // name (globals, dynamic vars, captured-outer writes). Mark env
                // dirty so the caller re-syncs its locals. The compiled fast
                // paths above instead rely on their own scoped-overlay merge to
                // signal env_dirty only when a captured-outer write happened, so
                // a pure compiled call no longer forces a per-call locals pull.
                let mut proto_failed: Option<RuntimeError> = None;
                if self.has_proto_cached_sym(name, name_sym)
                    && let Some(def) = self.vm_resolve_trivial_proto_candidate(
                        name,
                        &args,
                        &mut proto_failed,
                        site,
                    )
                {
                    // VM-native proto dispatch (ledger §D, multi-dispatch VM-ization):
                    // a trivial-body proto (`proto foo {*}` / bodyless) resolves its
                    // winning multi candidate via the VM-owned registry (phase ②) and
                    // runs it as compiled bytecode, bypassing the tree-walk proto body
                    // + `__PROTO_DISPATCH__` round-trip and the candidate body's own
                    // `run_block`. Non-trivial proto bodies, unresolved/ambiguous
                    // candidates, and non-OTF-compilable candidates return None from
                    // the resolver above and fall through to the interpreter, which
                    // produces the proper dispatch result / X::Multi::NoMatch error.
                    // `nextsame`/`callsame`/`callwith`/`samewith` from the selected
                    // candidate still work because compile_and_call_function_def pushes
                    // the same multi-dispatch + samewith frames the interpreter would.
                    self.run_trivial_proto_winner(
                        Some(code),
                        (name, name_sym),
                        &def,
                        (args, arg_sources),
                        compiled_fns,
                        site,
                    )
                } else if let Some(e) = proto_failed {
                    // The trivial proto's candidate resolution raised: that is
                    // the call's error, raised once (#20035).
                    Err(e)
                } else if self.has_proto_cached_sym(name, name_sym)
                    && let Some(result) = self.vm_try_run_nontrivial_proto_body(
                        name,
                        args.clone(),
                        compiled_fns,
                        site,
                    )
                {
                    // VM-native non-trivial proto body (ledger §D): a proto with a
                    // real body (`proto foo($x) { say "x"; {*} }`) runs that body as
                    // compiled bytecode instead of tree-walking it. The `{*}` inside
                    // still redispatches to the winning multi candidate through the
                    // existing proto-dispatch handler. Non-OTF-eligible protos return
                    // None and fall through to the interpreter unchanged.
                    result
                } else if self.has_multi_candidates_cached_sym(name_sym)
                    && !self.has_proto_cached_sym(name, name_sym)
                {
                    // User-defined multi candidates take priority over builtins.
                    // Resolve the winning candidate Interpreter-side via the same resolver
                    // call_function_fallback uses (③ PR-3, ledger §2). When the
                    // winner is unambiguous and OTF-compilable, run it as compiled
                    // bytecode instead of tree-walking through the interpreter.
                    // Ambiguity is the resolver's `Err` (`Resolved`), so a
                    // Some(def) here is already an unambiguous winner.
                    // Non-otf-compilable (where/default/code-param) and
                    // no-match/ambiguous all fall through to call_function_fallback,
                    // which re-resolves and raises X::Multi::Ambiguous / NoMatch.
                    // The selected candidate's own redispatch (`nextsame`/`callsame`/
                    // `callwith`) still works because compile_and_call_function_def
                    // pushes the same multi-dispatch frame the interpreter would.
                    // Skip names the interpreter must handle natively even when a
                    // multi candidate is registered for them: native Test routines
                    // (is-eqv/is-deeply/…) register multi stubs but are implemented
                    // in Rust, so OTF-compiling the stub bypasses the native handler
                    // and corrupts behaviour (regressed S16-io/words.t,
                    // S32-io/slurp.t via is-eqv). Mirrors the non-builtin OTF path's
                    // is_interpreter_handled_function gate below.
                    if !self.is_interpreter_handled_function(name)
                        // Sound multi-function resolution cache: for a type+arity-
                        // deterministic multi this returns the winner without the
                        // per-call registry walk + candidate match/rank/dedup;
                        // value-dependent / un-keyable / ambiguous calls resolve
                        // fresh (byte-identical to `resolve_function_with_types`).
                        && let Some(def) = match multi_def_memo.take() {
                            // Already resolved by `find_compiled_function_memo`
                            // above, and only ever memoised when that answer is
                            // a pure function of the argument type keys.
                            memoised @ Some(_) => memoised,
                            // The memoised resolution found no winner: the
                            // fallback below says so, without resolving again.
                            None if multi_def_failed.is_some() => None,
                            None => loan_env!(self, resolve_function_multi_cached(name, &args)).ok().flatten(),
                        }
                        // A genuine multi candidate: the name is multi-cached, so
                        // `compile_and_call_function_def` never name-caches this
                        // candidate — a default param is safe here (unlike the
                        // single/builtin-shadow paths). See
                        // `def_is_otf_compilable_multi_candidate`.
                        && def_is_otf_compilable_multi_candidate(&def)
                    {
                        self.note_multi_light_def_call(
                            Some(code),
                            (name, name_sym),
                            &args,
                            &def,
                            None,
                            site,
                        );
                        let fetches_proxy = Self::def_fetches_returned_proxy(&def);
                        self.dispatch
                            .set_pending_call_arg_sources_shared(arg_sources.clone());
                        let result = self.compile_and_call_function_def_named::<true>(
                            &def,
                            args,
                            compiled_fns,
                            None,
                            name_sym,
                            site,
                        );
                        self.dispatch.set_pending_call_arg_sources(None);
                        let result = result?;
                        loan_env!(self, maybe_fetch_rw_proxy(result, fetches_proxy))
                    } else {
                        crate::vm::vm_stats::record_function_fallback(name);
                        self.dispatch
                            .set_pending_call_arg_sources_shared(arg_sources);
                        let result = self.vm_call_function_fallback_with(
                            name,
                            &args,
                            multi_def_failed.take(),
                            site,
                        );
                        self.dispatch.set_pending_call_arg_sources(None);
                        let result = result?;
                        loan_env!(self, maybe_fetch_rw_proxy(result, true))
                    }
                } else if multi_def_failed.is_none()
                    && loan_env!(self, user_function_matches_call(name, &args, site))?
                {
                    // A user-defined sub shadows a same-named builtin (③ PR-2). When
                    // the resolved def is a plain single candidate that is
                    // OTF-compilable, run it as compiled bytecode — but resolve it
                    // explicitly and DO NOT fall through to the native arm below
                    // (which would pick the shadowed builtin). proto / multi cases
                    // (this branch is reached by proto'd multis, since the non-proto
                    // multi fork above did not fire) must keep going through
                    // call_function_fallback so candidate dispatch stays correct;
                    // complex-bodied / complex-signature shadows likewise tree-walk.
                    //
                    // Restrict the OTF takeover to genuine builtin shadows: this
                    // branch is also reached by ordinary module/dynamic user subs
                    // (not in compiled_fns) whose args strictly match, and
                    // def_is_otf_compilable does not catch every construct that needs
                    // the interpreter (e.g. a nested `sub` whose `when` control flow
                    // must not escape the enclosing routine — Test::Util's
                    // is-deeply-junction). Those keep tree-walking unchanged.
                    if !self.has_proto_cached_sym(name, name_sym)
                        && !self.has_multi_candidates_cached_sym(name_sym)
                        && let Some(def) = loan_env!(self, resolve_function_with_types(name, &args))
                            .ok()
                            .flatten()
                    {
                        let is_builtin = crate::runtime::Interpreter::is_builtin_function(name);
                        // Prefer the cross-thread shared captured body for a
                        // `state`-bearing module sub (compiled_fns expansion): one
                        // shared body across threads keeps its `state` cell shared,
                        // which the per-call OTF recompile below cannot.
                        if !is_builtin && let Some(shared) = self.imported_state_body_for_def(&def)
                        {
                            // The routine's own package: its registration id,
                            // which scopes its `state`, is recorded there.
                            let result = self.call_shared_state_body(
                                &shared,
                                args,
                                compiled_fns,
                                def.package,
                                name_sym,
                                site,
                            )?;
                            return loan_env!(
                                self,
                                maybe_fetch_rw_proxy(result, shared.fetches_returned_proxy())
                            );
                        }
                        let gate_ok = if is_builtin {
                            // Genuine builtin shadow: strict gate (no default —
                            // name-cache pollution hazard, PR #3546).
                            def_is_otf_compilable(&def)
                        } else {
                            // Non-builtin module/dynamic single sub: defaults are
                            // name-cache-safe here (no builtin to mis-bind), but
                            // interpreter-coupled bodies/signatures stay excluded.
                            def_is_otf_compilable_module_single(&def)
                        };
                        if gate_ok {
                            let fetches_proxy = Self::def_fetches_returned_proxy(&def);
                            // The binder names an `is rw` parameter's caller
                            // variable from these (mutsu#10520).
                            self.dispatch
                                .set_pending_call_arg_sources_shared(arg_sources.clone());
                            let result = self.compile_and_call_function_def_named::<false>(
                                &def,
                                args,
                                compiled_fns,
                                trir_args.map(|raw| (code, raw)),
                                name_sym,
                                site,
                            );
                            self.dispatch.set_pending_call_arg_sources(None);
                            let result = result?;
                            return loan_env!(self, maybe_fetch_rw_proxy(result, fetches_proxy));
                        }
                    }
                    crate::vm::vm_stats::record_function_fallback(name);
                    self.dispatch
                        .set_pending_call_arg_sources_shared(arg_sources);
                    let result = self.vm_call_function_fallback_with(
                        name,
                        &args,
                        multi_def_failed.take(),
                        site,
                    );
                    self.dispatch.set_pending_call_arg_sources(None);
                    let result = result?;
                    loan_env!(self, maybe_fetch_rw_proxy(result, true))
                } else if let Some(crate::runtime::fallback_prefailed::NoWinner::Raised(e)) =
                    multi_def_failed.take_if(|failed| failed.raised())
                {
                    // Two of the user's candidates tie, or a `where` of one
                    // died: the call's own error, not a call of the builtin
                    // that has the name too (#24026).
                    Err(e)
                } else if loan_env!(self, user_only_sub_hides_builtin(name, &args)) {
                    // An `only` sub the user declared under this name hides the
                    // same-named builtin completely (rakudo: `sub pick(Int, Int)`
                    // makes `pick(1, "two")` a binding failure, never a call to
                    // `&CORE::pick`). The matching test above said the arguments
                    // do NOT fit that signature, so without this arm the native
                    // arm below would answer the call and the binding failure
                    // would vanish (GH #8064). Hand it to the interpreter, which
                    // raises the X::TypeCheck::Binding::Parameter / arity error
                    // the declared signature calls for.
                    crate::vm::vm_stats::record_function_fallback(name);
                    self.dispatch
                        .set_pending_call_arg_sources_shared(arg_sources);
                    let result = self.vm_call_function_fallback_with(
                        name,
                        &args,
                        multi_def_failed.take(),
                        site,
                    );
                    self.dispatch.set_pending_call_arg_sources(None);
                    let result = result?;
                    loan_env!(self, maybe_fetch_rw_proxy(result, true))
                } else if self.env_key_imported_here(Symbol::intern(&format!("&{name}")))
                    && let Some(callable) = self.lexical_amp_var_callable(Some(code), name)
                {
                    // A custom EXPORT hook can install an imported CODE alias
                    // without registering a FunctionDef (List::Util does this
                    // for its :SUPPORTED tag). That alias still shadows a
                    // same-named CORE routine, so resolve it before native
                    // dispatch just as a normal imported sub does.
                    self.dispatch
                        .set_pending_call_arg_sources_shared(arg_sources.clone());
                    let result = self.call_lexical_callable_with_sources(
                        callable,
                        args,
                        &arg_sources.as_deref().map(|sources| (**sources).clone()),
                        Some(compiled_fns),
                    );
                    self.dispatch.set_pending_call_arg_sources(None);
                    result
                } else if let Some(native_result) =
                    self.try_native_arm(code, name_sym, &mut args, site)
                {
                    self.caches.native_arm_answered = Some(name_sym);
                    native_result
                } else if !self.is_interpreter_handled_function(name)
                && !self.has_multi_candidates_cached_sym(name_sym)
                // A proto whose `where` refused the arguments above (`M::v(1)`)
                // is not passed by here.
                && !self.proto_constrains_its_values(name, name_sym)
                && let Some(def) = loan_env!(self, resolve_function_with_types(name, &args)).ok().flatten()
                // Only OTF-compile simple functions: no default params, no
                // code params (&foo), no where constraints, no closures.
                && def_is_otf_compilable(&def)
                {
                    let fetches_proxy = Self::def_fetches_returned_proxy(&def);
                    let caller_code = trir_args.map(|raw| (code, raw));
                    // A module sub called from an exported one reaches here
                    // with no compiled entry in the caller's table; its `is rw`
                    // parameter still needs the caller variable's name
                    // (mutsu#10520).
                    self.dispatch
                        .set_pending_call_arg_sources_shared(arg_sources);
                    let result = self.compile_and_call_function_def_named::<false>(
                        &def,
                        args,
                        compiled_fns,
                        caller_code,
                        name_sym,
                        site,
                    );
                    self.dispatch.set_pending_call_arg_sources(None);
                    let result = result?;
                    loan_env!(self, maybe_fetch_rw_proxy(result, fetches_proxy))
                } else if let Some(result) = self.try_prelude_primitive(name, &args) {
                    result
                } else if let Some(callable) = self.lexical_amp_var_callable(Some(code), name) {
                    // Pure lexical `&name` callable (a `&code` parameter or
                    // `my &f = ...` with no same-named package sub): dispatch
                    // Interpreter-natively via vm_call_on_value instead of the interpreter
                    // terminal (Track A, ledger §2). Builtin priority is preserved
                    // because try_native_function already ran above. Dynamic vars
                    // (`my $*ERR` in the caller) stay visible because
                    // call_compiled_closure roots the closure frame at the live
                    // caller env (scoped_child) and the captured-env merge is
                    // or_insert (parent-chain aware), so it never shadows them.
                    self.call_lexical_callable_with_sources(
                        callable,
                        args,
                        &arg_sources.as_deref().map(|sources| (**sources).clone()),
                        Some(compiled_fns),
                    )
                } else if let Some(result) = self.try_native_io_function(name, &args) {
                    // File/FS builtin function (`slurp`/`open`/`unlink`/…). Every
                    // user-sub resolution path (compiled_fns / multi / user_function_
                    // matches / OTF) was tried above, so a user `sub slurp` still wins;
                    // reaching here means the builtin operating on the VM-owned
                    // io_handles store + filesystem. Dispatch it natively instead of
                    // recording a tree-walk fallback (§D state ownership ③, function
                    // forms). The `builtin_*` impls are exactly what call_function
                    // routes to (no arg-sources: FS routines have no rw params) =>
                    // byte-identical.
                    let result = result?;
                    loan_env!(self, maybe_fetch_rw_proxy(result, true))
                } else if let Some(result) = self.try_native_collection_function(name, &args) {
                    // Pure list/coercion builtin function (`val`/`list`/`slip`/`hash`).
                    // User subs resolved above, so this is the builtin — dispatch
                    // natively instead of the tree-walk fallback (§D(b) dispatch
                    // chain). Same builtin_* impls as call_function => byte-identical.
                    let result = result?;
                    loan_env!(self, maybe_fetch_rw_proxy(result, true))
                } else if let Some(op) = name
                    .strip_prefix("infix:<")
                    .and_then(|s| s.strip_suffix('>'))
                {
                    // Builtin operator-as-function `infix:<op>(...)` (what `&infix:<+>`,
                    // `[+]`, hyper and `reduce` lower to). Every user-defined operator
                    // path (compiled_fns / multi / user_function_matches / OTF) was
                    // tried above, so reaching here means the builtin operator —
                    // dispatch it straight to the native `call_infix_routine` handler
                    // instead of recording a tree-walk fallback. This mirrors
                    // `call_function_fallback`'s infix arm exactly (the big
                    // `call_function` match has no infix arm, so both reach the same
                    // `call_infix_routine` on the same `self`), with the same
                    // arg-sources + rw-proxy handling => byte-identical. §D state
                    // ownership: the operator handlers are native Rust on VM state.
                    self.dispatch
                        .set_pending_call_arg_sources_shared(arg_sources);
                    let result = self.call_infix_routine(Self::normalize_unicode_infix(op), &args);
                    self.dispatch.set_pending_call_arg_sources(None);
                    let result = result?;
                    loan_env!(self, maybe_fetch_rw_proxy(result, true))
                } else {
                    self.dispatch_interpreter_terminal(
                        code,
                        name,
                        args,
                        arg_sources
                            .map(|sources| std::sync::Arc::unwrap_or_clone(sources).into_names()),
                        site,
                    )
                }
            }
        }
    }

    /// The last rung of [`Self::dispatch_func_call_inner`]'s ladder: a name no
    /// compiled routine, user sub or native table claimed runs through the
    /// interpreter's `call_function`, with the carrier bookkeeping around it.
    /// Out of line so the compiler-internal builtins that can only ever end
    /// here (`__mutsu_subscript_adverb`) enter it without asking the ladder.
    // Cost: O(1) beyond the selected builtin's own cost.
    pub(super) fn dispatch_interpreter_terminal(
        &mut self,
        code: &CompiledCode,
        name: &str,
        args: Vec<Value>,
        arg_sources: Option<Vec<Option<String>>>,
        site: &CallSite,
    ) -> Result<Value, RuntimeError> {
        // `substr-rw($s, ...)` outside an assignment hands back a Proxy that
        // reads and writes `$s`: pass the variable's shared cell, as an `is rw`
        // parameter binds it, so the Proxy aliases the container instead of
        // naming the variable (#14572).
        let mut args = args;
        if name == "substr-rw"
            && let Some(Some(var_name)) = arg_sources.as_ref().and_then(|s| s.first())
            && !crate::qualified::is_qualified(crate::symbol::Symbol::intern(var_name))
            && let Some(first) = args.first()
            && !first.is_container_ref()
        {
            args[0] = self.substr_rw_variable_cell(code, var_name, first.clone());
        }
        // Sync Interpreter locals to env before spawning threads so closures capture them
        if name == "start" {
            self.sync_env_from_locals_needed(code);
        }
        // `make` reads the CALLER's `$/`, which may live in a local
        // slot (a `method foo($/)` parameter) the interpreter
        // terminal below cannot see.
        if name == "make" {
            self.check_make_match_topic(code)?;
        }
        // EVAL/EVALFILE compile to bytecode and run on a sub-Interpreter, and
        // pseudo-package reads are reflective env lookups: the
        // interpreter is a carrier here, not a tree-walk fallback.
        // CARRIER (is_interpreter_carrier_function) vs TODO: compile to
        // bytecode (else branch = true tree-walk function fallback). The
        // record_* split already tracks this at runtime. See ledger §2/§C.
        if crate::vm::vm_call_dispatch::is_interpreter_carrier_function(name) {
            crate::vm::vm_stats::record_function_carrier(name);
        } else {
            crate::vm::vm_stats::record_function_fallback(name);
        }
        self.dispatch.set_pending_call_arg_sources(arg_sources);
        // Carrier writeback (mirrors `exec_exec_call_op`): an
        // interpreter carrier like `EVAL` writes caller lexicals
        // into env BY NAME; drain those writes into this frame's
        // slots so a subsequent slot read sees them. Previously
        // masked by the Nil-slot env fallback: an uninitialized
        // caller scalar's slot stayed Nil, so reads fell back to
        // env. With the Any seed (PLAN 8.5 step 3) the slot holds
        // a real value, so the writeback must be explicit
        // (t/require-expression.t `BEGIN try EVAL`).
        let reg_gen_before = self.types.registry_write_generation();
        let carrier_saved = self.coherence.begin_carrier();
        let result = self.vm_call_function_at(name, args, site);
        let written = self.coherence.end_carrier(carrier_saved);
        self.writeback_carrier_writes(code, &written);
        self.dispatch.set_pending_call_arg_sources(None);
        // Interpreter function calls (e.g. `require`) may register
        // new subs — invalidate function resolution caches. Only
        // when the call actually acquired a registry write guard,
        // though: a blanket bump here cleared the name-keyed caches
        // after EVERY interpreter-native builtin call (`make`, in a
        // grammar-action walk, is one per action), forcing a full
        // registry rescan per call.
        //
        // Not for a re-dispatch (`samewith`, `nextwith`, `callwith`, ...): it
        // only runs the next candidate's code, and any registration that code
        // performs announces itself through its own call or registration path.
        // Taking a registry write guard while resolving the next candidate is
        // not a change to the function set, and discarding every memo after it
        // made each `.new` through Red's `callwith`/`samewith` chain re-probe
        // `has_multi_*` for every name it then asked about again.
        if !matches!(
            name,
            "samewith" | "nextwith" | "callwith" | "callsame" | "nextsame"
        ) && self.types.registry_write_generation() != reg_gen_before
        {
            self.invalidate_fn_resolution();
        }
        // substr-rw / subbuf-rw return a Proxy that must be preserved
        // (not auto-FETCHed). So does a re-dispatch: it hands back
        // what the next candidate returned, and a Proxy subclass's
        // `new` doing `callwith(:$FETCH, :$STORE).VAR` wants the
        // Proxy itself (AttrX::Mooish's `AttrProxy`).
        // The value of an assignment through an `is rw` routine or method
        // (`f(...) = v`, `Type.m = v`) is the container it stored into, which a sunk
        // statement never reads: a FETCH here would run (and may die) where
        // Rakudo runs only the STORE.
        let auto_fetch = !matches!(
            name,
            "substr-rw"
                | "subbuf-rw"
                | "callwith"
                | "callsame"
                | "nextwith"
                | "nextsame"
                | crate::lvalue_call::ASSIGN_NAMED_SUB
                | crate::lvalue_call::ASSIGN_CALLABLE
                | crate::lvalue_call::ASSIGN_METHOD
        );
        let result = result?;
        // Set after the call: a block it ran may have made calls of its own.
        let name_sym = Symbol::intern(name);
        if super::vm_native_call_site::is_list_routine(name_sym) {
            self.caches.native_arm_answered = Some(name_sym);
        }
        if name == "make" {
            self.attach_made_to_match_topic(code, result.clone());
        }
        loan_env!(self, maybe_fetch_rw_proxy(result, auto_fetch))
    }

    /// Whether a resolved `FunctionDef` is simple enough to compile on-the-fly to
    /// bytecode and run via the Interpreter (instead of tree-walking it through the
    /// interpreter): a plain body and no default/where/code-signature/`&`-code
    /// params. Shared by the non-shadow OTF branch and the builtin-shadow forks
    /// (③ PR-2) so the same compilability gate is applied consistently.
    /// Resolve the winning multi candidate for a *trivial-body* proto so the VM
    /// can run it as compiled bytecode instead of falling back to the tree-walk
    /// proto body + `__PROTO_DISPATCH__` round-trip (ledger §D, multi-dispatch
    /// VM-ization). Returns `None` — leaving the existing interpreter fallback in
    /// place — whenever the bypass would not be byte-identical:
    ///
    /// - the name is interpreter-handled (e.g. a proto'd native Test routine);
    /// - the proto has a *non-trivial* body (statements around `{*}`), which must
    ///   still run;
    /// - no candidate resolves, or resolution is ambiguous (the interpreter then
    ///   raises the proper `X::Multi::NoMatch` / `X::Multi::Ambiguous`);
    /// - the winning candidate is not OTF-compilable, or declares `state` (whose
    ///   shared-cell identity the OTF body-fingerprint cache cannot preserve).
    ///
    /// A candidate resolution that raises (a candidate's `where` died, an
    /// ambiguous dispatch) answers `None` and leaves the error in `failed`:
    /// the caller raises it rather than letting the interpreter resolve the
    /// call again, so a `where` runs once per call, as in rakudo (#20035).
    pub(super) fn vm_resolve_trivial_proto_candidate(
        &mut self,
        name: &str,
        args: &[Value],
        failed: &mut Option<RuntimeError>,
        site: &CallSite,
    ) -> Option<Arc<crate::ast::FunctionDef>> {
        use crate::ast::{Expr, Stmt};
        if self.is_interpreter_handled_function(name) {
            return None;
        }
        let proto = self.resolve_proto_function_memoized(name)?;
        // A trivial proto body is empty (bodyless proto) or exactly `{*}` — only
        // then is bypassing the body safe. `{*}` parses to `Stmt::Expr(Whatever)`.
        // The compiler prepends line-tracking `SetLine` markers (no runtime
        // effect on dispatch), so ignore those when judging triviality.
        let significant: Vec<&Stmt> = proto.body.iter().filter(|s| !s.is_marker()).collect();
        let trivial = significant.is_empty()
            || (significant.len() == 1 && matches!(significant[0], Stmt::Expr(Expr::Whatever)));
        if !trivial {
            return None;
        }
        // The interpreter path raises what the proto refuses.
        if crate::runtime::proto_arity_refusal::proto_params_arity_refusal(&proto.param_defs, args)
            .is_some()
        {
            return None;
        }
        // A bodyless proto normally gates dispatch with its own signature, but
        // Rakudo permits a definedness-constrained proto to dispatch to a
        // candidate whose type is different (e.g. `proto f(Int:D) {*}` with a
        // `multi f(Complex:D)`). A proto with an ordinary nominal constraint
        // remains a hard gate, as pinned by S06-multi/proto.t. Check the proto
        // before resolving the candidate so the VM-native path preserves both
        // forms; a non-matching ordinary proto falls through to the interpreter
        // path, which raises X::TypeCheck::Argument.
        // A bare `(|)` capture takes every argument list, so it gates nothing.
        let mut proto_constraints = proto
            .param_defs
            .iter()
            .filter_map(|param| param.type_constraint.as_deref())
            .peekable();
        let proto_allows_candidate = proto_constraints.peek().is_some()
            && proto_constraints.all(|constraint| constraint.ends_with(":D"))
            // A value the proto refuses is refused, whatever its type says.
            && !crate::runtime::dispatch_proto_rewrite::proto_constrains_a_value(&proto.param_defs);
        // When the proto lets any candidate through, its match decides only
        // whether a dying check falls through; a signature with no code to
        // run (no `where`, sub-signature, user subset or coercion) cannot
        // die, so it is not matched at all.
        let proto_matches = proto.param_defs.is_empty()
            || is_bare_capture_signature(&proto.param_defs)
            || (proto_allows_candidate && self.types.proto_signature_runs_no_code(&proto.param_defs))
            // A `where` that dies is raised by the caller, like a
            // candidate's: matching again on the interpreter path would run
            // the `where` a second time, and a CATCH around the call would
            // handle the error twice (#22964).
            || match self.with_candidate_scope(&proto, |this| {
                this.method_args_match(args, &proto.param_defs)
            }) {
                Ok(matched) => matched,
                Err(e) => {
                    *failed = Some(e);
                    return None;
                }
            };
        if !proto_matches && !proto_allows_candidate {
            return None;
        }
        // A dispatch error is handed to the caller, which raises it.
        let def = match self.resolve_proto_candidate_with_types(name, args, site) {
            Ok(Some(def)) => def,
            // Every candidate was tried: the interpreter path would only try
            // them all again (#23833), but for a Junction it threads, a core
            // routine of the name, and a proto of another package (a role's,
            // called from a class that composes it), whose candidates are
            // looked up from there.
            Ok(None) => {
                if proto_matches
                    && proto.package == self.current_package_sym()
                    && !args
                        .iter()
                        .any(crate::runtime::class_dispatch::holds_junction)
                    && self.has_multi_candidates(name)
                    && !Self::is_builtin_routine_name(name)
                {
                    *failed = Some(self.multi_no_match_error(name, args));
                }
                return None;
            }
            Err(e) => {
                *failed = Some(e);
                return None;
            }
        };
        if def.empty_sig && !args.is_empty() {
            return None;
        }
        // A trivial-proto candidate is a genuine multi candidate (same caching
        // profile in `compile_and_call_function_def` regardless of defaults), so a
        // default param is safe to OTF here — see
        // `def_is_otf_compilable_multi_candidate`.
        if !def_is_otf_compilable_multi_candidate(&def) {
            return None;
        }
        Some(def)
    }

    /// Whether `name` has a proto that constrains the values it takes.
    // Cost: O(1) expected without a proto; else O(p), p = its parameters.
    fn proto_constrains_its_values(&mut self, name: &str, name_sym: Symbol) -> bool {
        self.has_proto_cached_sym(name, name_sym)
            && self
                .resolve_proto_function_memoized(name)
                .is_some_and(|proto| {
                    crate::runtime::dispatch_proto_rewrite::proto_constrains_a_value(
                        &proto.param_defs,
                    )
                })
    }

    /// Run a *non-trivial-body* proto (`proto foo($x) { say "x"; {*} }`) as
    /// compiled bytecode instead of tree-walking its body through the interpreter
    /// (ledger §D, multi-dispatch VM-ization). The proto body is rewritten so each
    /// `{*}` becomes a `__PROTO_DISPATCH__()` call, then compiled and run like any
    /// routine: its `{*}` redispatch still resolves and runs the winning multi
    /// candidate through the existing proto-dispatch handler (reached from the
    /// compiled body's `__PROTO_DISPATCH__` call), so behaviour — including the
    /// candidate's `nextsame`/`callsame` — is byte-identical to the interpreter.
    ///
    /// Returns `None` (leaving the interpreter fallback in place) whenever the
    /// bypass would not be safe / byte-identical:
    /// - the name is interpreter-handled, or has no proto / a *trivial* body
    ///   (handled by `vm_resolve_trivial_proto_candidate` instead);
    /// - the proto's signature or (rewritten) body is not OTF-compilable, or the
    ///   body declares `state` (whose shared-cell identity the fingerprint cache
    ///   cannot preserve).
    pub(crate) fn vm_try_run_nontrivial_proto_body(
        &mut self,
        name: &str,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Option<Result<Value, RuntimeError>> {
        if self.is_interpreter_handled_function(name) {
            return None;
        }
        let proto = self.resolve_proto_function_memoized(name)?;
        self.vm_try_run_resolved_proto_body(name, &proto, args, compiled_fns, site)
    }

    /// Run a selected proto through its compiled body. Aliases, operator
    /// spellings, and ordinary calls share this entry after resolution.
    pub(crate) fn vm_try_run_resolved_proto_body(
        &mut self,
        name: &str,
        proto: &crate::ast::FunctionDef,
        mut args: Vec<Value>,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Option<Result<Value, RuntimeError>> {
        use crate::ast::{Expr, Stmt};
        // Only handle *non-trivial* bodies here; the trivial (bodyless / `{*}`-only)
        // case is the trivial resolver's job. A bodyless proto (`def.body.empty`)
        // dispatches implicitly and must not be compiled here.
        let significant: Vec<&Stmt> = proto.body.iter().filter(|s| !s.is_marker()).collect();
        let trivial = significant.is_empty()
            || (significant.len() == 1 && matches!(significant[0], Stmt::Expr(Expr::Whatever)));
        if trivial {
            return None;
        }
        // ADR-0019 C8: a plan-derived proto already carries the bytecode for
        // its `{*}`-rewritten body, compiled once at declaration time — run
        // it directly instead of rewriting and OTF-compiling the AST on
        // every call. `state` in the proto body (the caching-proto pattern
        // `proto cached($a) { state %cache; ... {*} }`) is safe here: the
        // compiled routine is one fixed bytecode object shared by every call
        // (not re-derived per call), so its `state` cell's identity — keyed
        // by compiled opcode position — is as stable as any ordinary
        // routine's. A proto declared with signature *alternates* shares one
        // `state` cell across them the same way an ordinary multi does
        // (`t/multi-signature-alternates.t`).
        let (cf, pkg_sym) = if let Some(compiled) = proto.compiled_fn().cloned() {
            (compiled, proto.package)
        } else {
            // Fallback for a proto with no plan-compiled body — defensive; every
            // non-trivial package proto sub is plan-derived once C8 is complete,
            // but this keeps the OTF-compile path available for any def built
            // outside declaration-plan registration (e.g. a hand-built
            // `FunctionDef`). The body and the proto's own signature must be
            // OTF-compilable; its `{*}`s were parsed as `__PROTO_DISPATCH__()`
            // calls already (#10746).
            if !def_is_otf_compilable(proto) {
                return None;
            }
            let cf = self.otf_compile_function_def(proto);
            (cf, proto.package)
        };
        // `{*}` redispatch reads the args from `proto_dispatch_stack` (the
        // ORIGINAL proto args, matching the interpreter's
        // `call_proto_function`), so push that before the body runs and pop
        // after. No multi-dispatch frame is pushed for the proto body itself
        // — it is the dispatcher, not a candidate; the candidate's own
        // `nextsame` frame is set up by the proto-dispatch handler when `{*}`
        // runs.
        // The candidate that `{*}` runs takes the same containers as the body,
        // and would look a captured variable up by name from inside it (#25885).
        {
            let sources: Option<&[Option<String>]> = match &site.arg_sources {
                Some(sources) => sources.as_ref().map(|sources| sources.as_slice()),
                None => self.dispatch.pending_call_arg_sources().map(Vec::as_slice),
            };
            self.seat_captured_arguments(&proto.param_defs, &mut args, sources);
        }
        self.dispatch.push_proto_dispatch_frame(
            name.to_string(),
            args.clone(),
            None,
            site.literal_native_args,
        );
        // Prefer the proto body's own nested-sub table over the caller's
        // (ADR-0019 C6e-3c, mirrors `call_shared_state_body`): a proto body
        // that declares its own nested sub/multi/proto must resolve its own
        // `RegisterDecl` keys, not the caller's unrelated table.
        let fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
        let result =
            self.call_compiled_function_named(&cf, args, fns, pkg_sym, Symbol::intern(name), site);
        self.dispatch.pop_proto_dispatch_frame();
        Some(result)
    }

    /// VM-native `{*}` redispatch (ledger §D, multi-dispatch VM-ization step ②③):
    /// reached when a compiled proto body executes its rewritten `__PROTO_DISPATCH__()`
    /// call. Resolves the winning multi candidate from the proto-dispatch frame's
    /// original args and runs it as compiled bytecode via
    /// `compile_and_call_function_def` — the same path the trivial-proto fork uses —
    /// so the candidate body and its `nextsame`/`callsame`/`samewith` redispatch all
    /// run VM-natively instead of tree-walking through interpreter
    /// `call_proto_dispatch` and `run_block`. (The `is rw` writeback *through* a
    /// non-trivial proto body is a separate pre-existing gap — the proto-dispatch
    /// frame carries the proto's original args, not the caller's containers — and is
    /// unchanged here; it fails identically on the interpreter path.)
    ///
    /// Falls back to the interpreter's `call_proto_dispatch` (which owns the full
    /// `X::Multi::NoMatch` / `X::Multi::Ambiguous` reporting, `proto method`
    /// invocant handling, and the tree-walk `run_block`) whenever a VM-native run
    /// would not be byte-identical: a `proto method` `{*}` (invocant context), no
    /// resolvable / ambiguous candidate, an empty-sig candidate called with args, or
    /// a non-OTF-compilable / `state`-declaring candidate.
    pub(super) fn vm_call_proto_dispatch(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        // `{*}` is resolved from the callers (#10746): `Nil` when a method,
        // multi candidate or wrapper sits between it and the innermost proto
        // body, `X::NoDispatcher` when no caller has a dispatcher at all.
        let Some(frame) = self.resolve_onlystar()? else {
            return Ok(Value::NIL);
        };
        // `proto method` redispatch needs the invocant + the boundary-resolved
        // dispatch (ADR-0019 E9c-2) the interpreter owns; only proto *subs* run
        // compiled here.
        if frame.method_ctx.is_some() {
            return self.loan_env_for(|i| i.call_proto_dispatch());
        }
        // The winning candidate runs as a method call: a `{*}` inside it finds
        // the candidate's own dispatcher, not this proto body again.
        let call = self.dispatch.enter_method_call();
        let result = self.vm_dispatch_proto_frame(code, compiled_fns, frame, site);
        self.dispatch.leave_method_call(call);
        result
    }

    fn vm_dispatch_proto_frame(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
        frame: crate::runtime::ProtoDispatchFrame,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        if let Some(dispatcher) = &frame.dispatcher {
            return self.call_proto_frame_dispatcher(dispatcher, frame.args.clone());
        }
        let proto_name = frame.name.clone();
        let args = frame.args.clone();
        // `{*}` re-dispatches the proto call: its candidates rank that call's
        // literal arguments, not the argument-less `{*}` term's.
        let redispatch = crate::runtime::call_site::CallSite {
            literal_native_args: frame.literal_native_args,
            ..site.clone()
        };
        // `{*}` rw-redispatch (ledger §D): when the proto declares a scalar
        // `is rw`/`is raw` parameter, Rakudo redispatches `{*}` using the proto's
        // CURRENT (body-mutated) parameter, so a candidate's own rw write chains
        // back through the proto parameter to the caller. Rebuild the args from
        // the proto's current parameter values (live body locals) and pass
        // arg_sources naming the proto params, so the candidate's writeback lands
        // in the proto frame and the proto's own rw binding propagates it to the
        // caller at proto exit. `None` => unchanged (the common non-rw case).
        let (args, rw_arg_sources) = match self
            .resolve_proto_function(&proto_name)
            .and_then(|proto| self.proto_rw_redispatch_args(&proto.param_defs, &args, Some(code)))
        {
            Some((rebuilt, sources)) => (rebuilt, Some(sources)),
            None => (args, None),
        };
        // For rw redispatch the rebuilt args are plain values; a candidate's
        // `is rw` param requires a *writable* argument, which the multi-dispatch
        // writability check satisfies from `pending_call_arg_sources` (a named
        // source is as good as a VarRef). Set it before resolving so the rw
        // candidate matches, and clear it again on any interpreter fallthrough.
        let had_rw_sources = rw_arg_sources.is_some();
        if had_rw_sources {
            self.dispatch.set_pending_call_arg_sources(rw_arg_sources);
        }
        if let Some(def) = self
            .resolve_proto_candidate_with_types(&proto_name, &args, &redispatch)
            .ok()
            .flatten()
            && (!def.empty_sig || args.is_empty())
            // A proto candidate is a genuine multi candidate: its caching profile
            // in `compile_and_call_function_def` is identical with or without a
            // default param (caching keys on `has_multi_candidates_cached`, not on
            // defaults), so default-bearing candidates are as safe to OTF here as
            // the non-default ones already are. Permit defaults (see
            // `def_is_otf_compilable_multi_candidate`).
            && def_is_otf_compilable_multi_candidate(&def)
        {
            // pending_call_arg_sources is still set (resolution only reads it);
            // `compile_and_call_function_def`'s bind consumes it for the rw chain.
            let result =
                self.compile_and_call_function_def_at(&def, args, compiled_fns, None, &redispatch);
            if had_rw_sources {
                self.dispatch.set_pending_call_arg_sources(None);
            }
            return result;
        }
        // No candidate / ambiguous / empty-sig-with-args / non-OTF / state: the
        // interpreter re-resolves and produces the exact error or tree-walk result.
        if had_rw_sources {
            self.dispatch.set_pending_call_arg_sources(None);
        }
        self.loan_env_for(|i| i.dispatch_proto_frame(frame))
    }

    /// `{*}` rw-redispatch helper (ledger §D, multi-dispatch VM-ization): Rakudo
    /// redispatches `{*}` using the proto's CURRENT parameter, so a candidate's
    /// own `is rw` write chains back through the (possibly body-mutated) proto
    /// parameter to the caller's container. mutsu instead passes the proto's
    /// entry-time args, so a candidate's rw write either targets the caller
    /// directly (colliding with the proto's own writeback) or is lost.
    ///
    /// When the proto declares a scalar `is rw`/`is raw` positional parameter and
    /// its signature is a simple all-positional one, return rebuilt args (read
    /// from the proto's current parameter values — the live body locals when
    /// `code` is given, else env) and arg_sources naming the proto params, so the
    /// candidate binds its rw param with `source = <proto param>` and its
    /// writeback lands in the proto frame. Returns `None` (no rebuild, current
    /// behavior) for protos without a scalar rw/raw param or with a non-simple
    /// signature.
    pub(crate) fn proto_rw_redispatch_args(
        &self,
        proto_param_defs: &[crate::ast::ParamDef],
        orig_args: &[Value],
        code: Option<&CompiledCode>,
    ) -> Option<(Vec<Value>, Vec<Option<String>>)> {
        // The fixed positional params: drop the invocant and the variadic /
        // named catch-alls (a `proto method` always carries an implicit `%_`),
        // so a simple positional signature still qualifies. We only rebuild when
        // these fixed params exactly consume the call's positional args.
        let positional: Vec<&crate::ast::ParamDef> = proto_param_defs
            .iter()
            .filter(|pd| {
                !pd.is_invocant
                    && !pd.named
                    && !pd.slurpy
                    && !pd.double_slurpy
                    && !pd.onearg
                    && pd.sub_signature.is_none()
                    && pd.name != "%_"
                    && pd.name != "@_"
            })
            .collect();
        // All args must be positional, and the fixed positional params must
        // exactly consume them (no slurpy mopping up extras).
        if positional.len() != orig_args.len()
            || orig_args.iter().any(|a| {
                matches!(
                    crate::runtime::types::unwrap_varref_value(a.clone()).view(),
                    ValueView::Pair(..) | ValueView::ValuePair(..)
                )
            })
        {
            return None;
        }
        // A scalar param is stored sigil-less, so its name starts with an ASCII
        // letter / `_` (not `@`/`%`/`&`). Require at least one scalar rw/raw param
        // — the only case where the current value differs or a writeback link is
        // needed; `@`/`%` rw params propagate in-place by name already.
        let is_scalar_rw = |pd: &crate::ast::ParamDef| {
            pd.traits.iter().any(|t| t == "rw" || t == "raw")
                && pd.name != "_"
                && pd
                    .name
                    .as_bytes()
                    .first()
                    .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
        };
        if !positional.iter().any(|pd| is_scalar_rw(pd)) {
            return None;
        }
        let mut new_args = Vec::with_capacity(positional.len());
        let mut sources = Vec::with_capacity(positional.len());
        for (pd, orig) in positional.iter().zip(orig_args.iter()) {
            if is_scalar_rw(pd) {
                // Rebuild from the proto's CURRENT parameter value: a scalar rw
                // param is slot-only mid-body (not yet flushed to env), so read
                // the live body local slot first, then env, then the entry-time
                // arg as a last resort. arg_sources names the proto param so the
                // candidate's writeback chains back through it.
                let cur = code
                    .and_then(|c| c.locals.iter().position(|n| n == &pd.name))
                    .map(|slot| self.locals[slot].clone())
                    .or_else(|| self.env().get(&pd.name).cloned())
                    .unwrap_or_else(|| crate::runtime::types::unwrap_varref_value(orig.clone()));
                new_args.push(crate::runtime::types::unwrap_varref_value(cur));
                sources.push(Some(pd.name.clone()));
            } else {
                // Non-rw params keep their original argument (a VarRef / container
                // carries the caller's aliasing for `@`/`%`/`is raw`-by-name
                // params); rebuilding to a plain current value would sever it.
                new_args.push(orig.clone());
                sources.push(None);
            }
        }
        Some((new_args, sources))
    }

    /// The OTF-compilation gates' body predicates for `def`, computed once and
    /// memoized on the def itself (`FunctionDef::body_facts_cache`).
    ///
    /// Each predicate walks the whole body AST, and the gates are evaluated on
    /// every slow-path call to the routine, so recomputing them per call was pure
    /// repeat work over immutable data. This is also the single place that reads
    /// `def.body` for these facts, so ADR-0019 C6 can later feed them from the
    /// compiler by changing one function.
    pub(crate) fn routine_body_facts(
        def: &crate::ast::FunctionDef,
    ) -> crate::ast::RoutineBodyFacts {
        *def.body_facts_cache
            .get_or_init(|| crate::ast::RoutineBodyFacts {
                needs_interpreter: function_body_needs_interpreter(&def.body),
                declares_state: Self::function_body_declares_state(&def.body),
                uses_return_rw: crate::opcode::body_uses_return_rw(&def.body),
                result_is_decontainerized: crate::ast::result_decont::result_is_decontainerized(
                    &def.param_defs,
                    &def.body,
                ),
                result_is_fresh_call: crate::ast::result_decont::raw_result_is_fresh_call(
                    &def.body,
                ),
                registration_identity: crate::ast::registration_identity_fingerprint(
                    &def.params,
                    &def.param_defs,
                    &def.body,
                ),
            })
    }

    /// Return the shared captured body for a resolved module sub def IF routing it
    /// through that body (instead of a per-call OTF recompile) is both safe and
    /// beneficial. Currently narrowed to `state`-declaring module subs: the shared
    /// body — snapshotted into every thread's clone — lets `await (^N).map: { start
    /// f() }` accumulate `f`'s `state` into one cross-thread cell (the per-thread
    /// OTF path gives each thread its own body and its own cell). Non-`state` subs
    /// keep their existing OTF/tree-walk routing unchanged (zero blast radius). The
    /// body must already be captured (`imported_compiled_fns`) and must clear the
    /// same signature/body gate the OTF path requires (minus the `state` exclusion).
    pub(super) fn imported_state_body_for_def(
        &self,
        def: &crate::ast::FunctionDef,
    ) -> Option<std::sync::Arc<CompiledFunction>> {
        if self.module.imported_compiled_fns.is_empty()
            || !Self::routine_body_facts(def).declares_state
            || !def_module_single_sig_body_ok_ignoring_state(def)
        {
            return None;
        }
        let fp = def.body_fingerprint();
        self.module.imported_compiled_fns.get(&fp).cloned()
    }

    /// Invoke a shared captured module-sub body (`imported_state_body_for_def`)
    /// with `state_scope_id` reset to `None` for the duration of the body. A named
    /// routine's `state` is scoped to the *routine* (one cell keyed by the body's
    /// compiled position), NOT to any enclosing closure instance. When such a sub
    /// is called from inside a `start { … }` block, the ambient `state_scope_id`
    /// is the enclosing closure's id; letting it leak into the body would append a
    /// per-closure `#c<id>` suffix to the `state` key that `normalize_state_key`
    /// does not strip, giving each thread (and the parent) a *distinct* cross-thread
    /// cell — the exact reason `await (^N).map: { start f() }` failed to accumulate.
    /// Resetting to `None` makes every caller reach the same normalized key, so the
    /// shared cell accumulates (matching how a same-unit compiled `sub` is called).
    pub(super) fn call_shared_state_body(
        &mut self,
        shared: &Arc<CompiledFunction>,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
        pkg: Symbol,
        name: Symbol,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        let saved_scope = self.lexicals.state_scope_id.take();
        // Prefer the routine's own nested-sub table over the caller's
        // (ADR-0019 C6e-3c, mirrors `compile_and_call_function_def`): a
        // module sub with a nested declaration (e.g. a `proto ... {*}`
        // synthesizes a `state` var, routing it through this shared-body
        // path even with no user-written `state`) must resolve its own
        // `RegisterDecl` keys, not the caller's unrelated table.
        let fns = shared.compiled_fns.as_deref().unwrap_or(compiled_fns);
        // Every other full call path pushes the samewith context; this one
        // (taken by any routine with a `state` variable) did not, so `samewith`
        // in such a body died "outside of a dispatch context".
        let pushed_samewith = shared.code.uses_samewith;
        if pushed_samewith {
            self.dispatch
                .push_samewith_context(name.as_str(), None, None);
        }
        let result = self.call_compiled_function_named(shared, args, fns, pkg, name, site);
        if pushed_samewith {
            self.dispatch.pop_samewith_context();
        }
        self.lexicals.state_scope_id.set(saved_scope);
        result
    }

    /// True if the body declares a `state` variable anywhere (recursing through
    /// nested blocks, but not into nested routines or closures, which own
    /// their `state`).
    // Cost: O(n), n = size of `body` outside nested closures and routines.
    pub(crate) fn function_body_declares_state(body: &[crate::ast::Stmt]) -> bool {
        crate::routine_scans::declares_state(body)
    }
}

/// Bind a cached target's lifetime to the table that vouches for it.
///
/// # Safety
/// `ptr` must have been taken from `fns` while `fns.id()` had the value the
/// caller compared against, and `fns` must not have been mutated since.
#[inline]
pub(super) unsafe fn ic_target(
    _fns: &CompiledFns,
    ptr: *const Arc<CompiledFunction>,
) -> &Arc<CompiledFunction> {
    unsafe { &*ptr }
}

/// Names of builtin listops/functions that a same-named user-defined
/// subroutine may shadow. When both exist, the user sub wins.
///
/// This is intentionally narrow: most user subs don't conflict with a
/// builtin, and unconditionally routing every `has_function` name through
/// `call_function_fallback` changes dispatch in ways that affect things
/// like MAIN/GENERATE-USAGE handling.
/// True if the `&name` value in env comes from a lexical override
/// (e.g. `sub callit(&foo) { ... }`) rather than the normal package
/// binding for the named sub. A lexical override has a different
/// identity (its stored `SubData.name` does not match `name`) — either
/// because it's an anonymous block passed as `&foo`, or because it's a
/// different sub with the same parameter name.
/// Whether `callable` was declared in the compilation unit `code` belongs
/// to. A `sub EXPORT`-installed `&name` is a lexical import of the
/// *importing* unit (#8746); inside the exporting module itself the bare
/// name keeps its own lexical meaning, so a wrapper `-> |c { name(|c) }`
/// around a same-named inner import calls that import, not itself.
pub(super) fn callable_declared_in_unit_of(callable: &Value, code: &CompiledCode) -> bool {
    match (callable.view(), code.source_file) {
        (ValueView::Sub(sub), Some(file)) => sub.source_file == Some(file),
        _ => false,
    }
}

/// Control-flow / dispatch-control names that must never be taken over by
/// the lexical `&`-var Interpreter dispatch: the interpreter's call_function match
/// implements their non-local semantics (loop control, gather/take,
/// multi-dispatch redirection), and a lexical `&return`-style binding
/// dispatched as a plain closure would lose them (or recurse infinitely).
fn is_control_flow_function_name(name: &str) -> bool {
    matches!(
        name,
        "return"
            | "return-rw"
            | "take"
            | "take-rw"
            | "emit"
            | "done"
            | "last"
            | "next"
            | "redo"
            | "proceed"
            | "succeed"
            | "leave"
            | "die"
            | "fail"
            | "warn"
            | "exit"
            | "callsame"
            | "nextsame"
            | "callwith"
            | "nextwith"
            | "samewith"
            | "nextcallee"
            | "lastcall"
            | "make"
            | "start"
    )
}

/// Whether a bare call `name(...)` may dispatch to a lexical `&name`
/// callable: not a builtin / interpreter-handled / carrier / control-flow
/// name, and (unless `&name` is an imported alias) no same-named package
/// sub / proto / multi, whose shadow case is handled separately.
///
/// Cost: O(1) hashed probes, plus the anchor-unit walk of
/// `env_key_imported_here` when some unit imported `&name`.
/// Whether `data` is a multi dispatcher value one of whose captured
/// candidates returns a container (`is rw`).
// Cost: O(c), c = captured candidates.
fn dispatcher_has_container_candidate(data: &crate::value::SubData) -> bool {
    matches!(
        data.env
            .get_sym(crate::symbol::wk::multi_dispatch_candidates())
            .map(Value::view),
        Some(ValueView::Array(cands, _))
            if cands.iter().any(|c| matches!(c.view(), ValueView::Sub(d) if d.candidate_returns_container()))
    )
}

/// The candidates `data` dispatches to when it is a multi dispatcher value.
// Cost: O(c), c = captured candidates.
pub(crate) fn dispatcher_candidates(data: &crate::value::SubData) -> Option<Vec<Value>> {
    match data
        .env
        .get_sym(crate::symbol::wk::multi_dispatch_candidates())?
        .view()
    {
        ValueView::Array(candidates, _) => Some(candidates.iter().cloned().collect()),
        _ => None,
    }
}

/// Whether a signature is exactly one bare capture parameter (`(|)`, no
/// name, type, `where` or sub-signature), which binds any argument list.
// Cost: O(1).
fn is_bare_capture_signature(params: &[crate::ast::ParamDef]) -> bool {
    matches!(params, [pd] if pd.name == "_capture"
        && pd.slurpy
        && pd.sigilless
        && !pd.named
        && pd.type_constraint.is_none()
        && pd.where_constraint.is_none()
        && pd.sub_signature.is_none()
        && pd.outer_sub_signature.is_none())
}

pub(super) fn def_is_otf_compilable(def: &crate::ast::FunctionDef) -> bool {
    // `where` constraints are NOT excluded: the winning multi candidate is
    // resolved by `resolve_function_with_types` / `resolve_proto_candidate_with_types`,
    // which already evaluate `where` (via `args_match_param_types`) to pick
    // the winner, so the resolved def already satisfies its `where`. The
    // compiled binding path (`call_compiled_function_named` ->
    // `bind_function_args_values`) re-checks `where` and raises the same
    // `X::TypeCheck::Binding::Parameter` the interpreter would on failure
    // (for single candidates), and merges the `&name` Sub's captured env so
    // a `where` referencing closure variables resolves them — byte-identical
    // to the interpreter fallback (ledger §D, multi-dispatch VM-ization).
    //
    // A `&callback` parameter is also NOT excluded: it binds and is invoked
    // (`cb()`, `cb($x)`) exactly like any compiled local, including blocks,
    // `&name`-passed subs, and closures over outer lexicals. A `&cb` with an
    // explicit code signature (`&cb:(Int)`, `code_signature`) is now allowed
    // too: the winning candidate is picked by `resolve_function_with_types`
    // (which matches the callback's signature against `code_signature`), so the
    // resolved def already satisfies it and the compiled binding just binds the
    // callable — byte-identical to the interpreter. Any cross-candidate
    // ambiguity (`&c:(Int)` vs untyped `&c`) is a *resolution*-level gap that
    // fires identically with or without OTF, so it is unaffected. Only a param
    // with a default value stays excluded here (the name-cache-pollution /
    // builtin-shadow hazard, PR #3546 — allowed at genuine multi sites via
    // `def_is_otf_compilable_multi_candidate`).
    !crate::runtime::Interpreter::routine_body_facts(def).needs_interpreter
        && def.param_defs.iter().all(|pd| pd.default.is_none())
}

/// Like `def_is_otf_compilable`, but also permits a parameter with a default
/// value. Safe ONLY at a genuine *multi*-candidate dispatch site (the
/// `has_multi_candidates_cached` branch): there `compile_and_call_function_def`
/// does NOT name-cache the compiled candidate (the name is multi-cached, so
/// its `!has_multi_candidates_cached` guard is false), so a default-bearing
/// candidate cannot pollute the name-keyed `otf_call_cache` and mis-bind a
/// later same-named call — the builtin-shadow hazard that deferred the blanket
/// default-OTF (PR #3546: Test::Util's `our sub run(Str, Str = '')` shadowing
/// the `run` builtin). The compiled binding (`bind_function_args_values`)
/// evaluates defaults exactly as the interpreter does, so this is
/// byte-identical (ledger §D, multi-dispatch VM-ization). (For non-builtin
/// single module/dynamic subs, the name-cache is also safe — see
/// `def_is_otf_compilable_module_single`, which carries extra body/signature
/// gates those subs need.)
pub(crate) fn def_is_otf_compilable_multi_candidate(def: &crate::ast::FunctionDef) -> bool {
    // `code_signature` params (`&cb:(Int)`) are allowed: the multi resolver
    // already picked this candidate by matching the callback's signature, so
    // the compiled binding only binds the callable (byte-identical). Defaults
    // are allowed because a multi site does not name-cache the candidate.
    !crate::runtime::Interpreter::routine_body_facts(def).needs_interpreter
}

/// Check if a function body contains constructs that require the full
/// interpreter path — now only a top-level `class`/`role` declaration.
///
/// A `start { … }` in the body used to force the interpreter here too, on
/// the theory that a spawned block needs the tree-walk path "for proper
/// thread spawning". That exclusion is gone (2026-08-22): `start` compiles
/// like any other call. Three facts made it indefensible:
///
///   - The single largest dispatch arm never consulted it. Ordinary module/
///     dynamic single subs are gated by `def_is_otf_compilable_module_single`,
///     which has admitted `start`-containing bodies since ADR-0019 C6e-2c —
///     the compiled caller-env merge excludes the callee's own params,
///     so a recursive sub's param
///     re-bind can no longer clobber a spawned closure's capture
///     (t/start-body-param-compiled.t). Only the *multi* candidate, proto
///     and builtin-shadow gates still saw this predicate, so identical
///     bodies compiled or tree-walked purely by declaration form.
///   - It only ever caught `start` in expression-statement position (or
///     inside a call/method-call argument). `my $p = start { … };` is a
///     `Stmt::VarDecl`, which this walk does not descend into at all, so the
///     most common way to write a `start` block already compiled.
///   - Removing it is behaviour-preserving in practice: the recursive
///     multi/proto shapes the gate was protecting (fib, fan-out, a `Str`
///     param read after an `await`) produce raku-identical results on the
///     compiled path — pinned by t/start-multi-candidate-compiled.t.
// Cost: O(n), n = size of the body's expression statements.
pub(crate) fn function_body_needs_interpreter(body: &[crate::ast::Stmt]) -> bool {
    crate::routine_scans::declares_type_at_top(body)
}

/// Whether a *non-builtin* single module/dynamic sub (reached via the
/// `user_function_matches_call` branch) is safe to OTF-compile to bytecode
/// instead of tree-walking through `call_function_fallback`.
///
/// A genuine builtin shadow is gated by `def_is_otf_compilable` (PR-2), but
/// an ordinary module sub may contain interpreter-coupled constructs that
/// `def_is_otf_compilable` does not catch, whose semantics are NOT preserved
/// when the def is compiled standalone on-the-fly:
///   - a `state` variable shared across `start` threads (a routine's state
///     lives in a shared cell that a per-thread OTF recompile would sever —
///     t/concurrent-state-var; admitted via the cross-thread shared captured
///     body, `imported_state_body_for_def`).
///
/// `start` bodies were excluded until ADR-0019 C6e-2c: a recursive sub whose
/// start closure captured a param used to get its capture clobbered by the
/// recursive call's param re-bind under OTF (t/start-block-return-value.t
/// test 3). The compiled caller-env merge now excludes the callee's own
/// params, so each invocation's binding
/// stays isolated from the thread env the closure reads — verified by A/B
/// (full `t/` + all whitelisted S17/S07-hyperrace/integration roast files,
/// zero failures; pinned by t/start-body-param-compiled.t). The *other*
/// gates (`def_is_otf_compilable`, `def_is_otf_compilable_multi_candidate`)
/// kept a blanket `start` exclusion until 2026-08-22, when it was dropped
/// from `function_body_needs_interpreter` for the same reason — see that
/// function's doc.
///
/// A sigilless *scalar* (`\x`) param whose alias writeback crosses an `EVAL`
/// boundary was also historically excluded (t/sigilless-params) — compiled-
/// safe since C6e-2a.
///
/// Formerly-excluded body constructs verified OTF-safe and now admitted
/// (§3 fallback removal, 2026-07-11/12): nested sub/proto/token decls
/// (non-local `when` control flow stays inside the nested routine —
/// Test::Util's `is-deeply-junction`), `subtest`, `CATCH`/`CONTROL`
/// handlers, phasers (ENTER/LEAVE), `once`, and nested class/role/grammar
/// decls (same-named `my` classes stay distinct via `decl_id`; captured
/// lexicals, inheritance, parameterized roles and grammar parsing all
/// match raku). All run through the same VM ops the precompiled path
/// uses; pinned by t/module-sub-otf-interpreter-constructs.t.
///
/// `EVAL`/`EVALFILE` are also admitted (2026-07-12, after the #4435 EVAL
/// CALLER-frame fix): `eval_eval_string` runs on `self` with the live
/// `self.env`, so an EVAL inside an OTF-compiled body sees the same
/// lexical scope and CALLER:: frame layout as under the tree-walk path —
/// param/lexical reads and writes, nested sub declarations, CALLER::
/// depth resolution, `$_`, module-private sibling calls, and CATCH around
/// a dying EVAL all verified raku-identical OTF vs interpreter (pinned by
/// t/module-sub-otf-interpreter-constructs.t).
///
/// `is rw`/`is raw`/`is copy`/`is readonly`/`is required` params are NOW
/// allowed (§2 multi-dispatch VM-ization): the compiled binding already
/// honored them for builtin shadows, and the rw/raw caller writeback carries
/// a compile-time caller slot (#4091). `is encoded(...)` (NativeCall
/// marshalling) is allowed too (ADR-0019 C6e-3c): it is inert on both
/// dispatch arms, since the shared compiled binder
/// (`bind_function_args_values`) only branches on `rw`/`raw`/`copy`/
/// `invocant`.
///
/// Defaults ARE allowed (name-cache-safe: no same-named builtin to mis-bind,
/// and a single candidate always resolves to this def). Bodies and
/// signatures that pass this gate compile and run identically OTF vs
/// precompiled (ledger §D, multi-dispatch VM-ization). Being too strict here
/// is harmless — it just keeps the sub on the interpreter fallback.
///
/// `is test-assertion` IS allowed: `call_compiled_function_named` pushes the
/// test-assertion line context, so an assertion failing inside an OTF-compiled
/// helper reports the same caller line the interpreter path would (whatever
/// the parser stamped on the call's caller-line marker).
/// The signature/body gates a module single sub must pass to be run as
/// compiled bytecode, EXCLUDING the `state` check. Factored out of
/// `def_is_otf_compilable_module_single` so the shared-captured-body path
/// (`imported_state_body_for_def`) can admit a `state`-bearing module sub —
/// which the per-call OTF path excludes (a per-thread recompile severs the
/// shared `state` cell), but which the cross-thread shared captured body
/// handles correctly.
pub(crate) fn def_module_single_sig_body_ok_ignoring_state(def: &crate::ast::FunctionDef) -> bool {
    // Parameter shapes no longer gate compilation. ADR-0019 C6e-2a made a
    // sigilless *scalar* (`\x`) compiled-safe (the compiled return path
    // flushes its final value through the `__mutsu_sigilless_alias::`
    // chain before the caller-env merge — vm_call_named_inner — which
    // covers the EVAL-boundary caller-alias writeback that used to require
    // the interpreter arm; t/sigilless-params.t test 3). C6e-2b lifted the
    // sub-signature (destructuring) exclusion too: binding runs through
    // the shared `bind_function_args_values` on both arms, and the
    // destructured elements bind read-only, so the historical exclusion
    // reason (caller-alias writeback) never applied to them
    // (t/subsig-param-compiled.t). C6e-2c lifted the last *body* exclusion
    // (`start`-containing bodies — see the gate doc above). C6e-3c lifted
    // the last param-trait exclusion (`is encoded(...)`, see the gate doc
    // above), so no parameter shape or trait gates compilation anymore.
    def.param_defs.iter().all(|pd| {
        pd.traits.iter().all(|t| {
            matches!(
                t.as_str(),
                "copy" | "rw" | "raw" | "readonly" | "required" | "encoded" | "item" | "onearg"
            )
        })
    })
}

pub(super) fn def_is_otf_compilable_module_single(def: &crate::ast::FunctionDef) -> bool {
    // §2 (multi-dispatch VM-ization): `is rw`/`is raw` no longer force the
    // interpreter fallback. The non-module gate (`def_is_otf_compilable`) already
    // OTF-compiles rw subs, and the rw-arg writeback now carries a compile-time
    // caller slot (#4091), so the compiled binding refreshes the caller variable
    // identically to the interpreter — including across an EVAL call boundary.
    //
    // Return types — plain, definite, subset AND coercion (`--> Foo:D()`)
    // — are all OTF-safe. The coercion exclusion was lifted 2026-07-12:
    // the compiled return path now drives the same COERCE dispatch the
    // interpreter does (custom COERCE multis, Nil/Failure passed as-is,
    // X::TypeCheck::Return / X::Coerce::Impossible on failure), verified
    // against raku with several coercion subs coexisting
    // (roast/S12-coercion/coercion-return.t + t/module-sub-otf-coercion-
    // return.t). Plain/definite returns already let Test::Util's
    // `make-temp-file`/`make-rand-path` (`--> IO::Path:D`, calling a
    // module-private sibling) OTF-compile (PR closure-env #3899/#3902
    // made module-level lexical + private-sibling reads work under OTF;
    // the chmod-IntStr allomorph fix unblocked S32-io/chdir.t).
    // Signature/body gates (shared with the cross-thread shared-body path):
    //   - parameter shapes no longer exclude: captures (`|c`) bind
    //     read-only, sigilless scalars (`\x`) are compiled-safe since
    //     ADR-0019 C6e-2a (the compiled return path flushes the alias
    //     chain before the caller-env merge, covering the EVAL-boundary
    //     writeback), and sub-signature destructuring since C6e-2b (shared
    //     binder, read-only elements);
    //   - standard binding-time traits (`is copy`/`is rw`/`is raw`/`is
    //     readonly`/`is required`) are OTF-safe (compiled binding honors them,
    //     rw/raw writeback carries the #4091 caller slot); NativeCall
    //     marshalling (`is encoded('utf8')`) is OTF-safe too since C6e-3c
    //     (the trait is inert on both dispatch arms).
    // Plus the `state` exclusion: a per-call OTF recompile would sever a
    // module sub's shared `state` cell (the cross-thread shared captured body,
    // `imported_state_body_for_def`, is the path that admits `state`).
    // A routine that carries its declaration's bytecode is not recompiled, so
    // its `state` keys are the same on every path that runs it.
    def_module_single_sig_body_ok_ignoring_state(def)
        && (def.compiled_fn().is_some()
            || !crate::runtime::Interpreter::routine_body_facts(def).declares_state)
}
