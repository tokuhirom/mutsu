use super::vm_call_eligibility::LightBindTrust;
use super::vm_return_check_frame::ReturningRoutine;
use super::*;

/// The value a positional argument's type constraint applies to: through the
/// `VarRef` tag a call site wraps a named variable in, and through a `Scalar`
/// container if one arrived.
///
/// A container's type, for parameter binding, is its value's type — `f($x)`
/// binds `$x`'s value whether or not the call site handed over the container.
/// The ordinary call path decontainerizes before it gets here, so this only
/// bites where something replays arguments verbatim: a `proto`'s `{*}`
/// stashes the caller's argument list and hands it to the winning candidate
/// untouched, so a container argument reached the check below as itself and
/// failed its own constraint ("expected Str, got Str" — `value_type_name`
/// looks through the container and [`crate::vm::vm_call_light::fast_type_check`] did not).
/// A TRIR generic call passes every by-variable argument as a container,
/// because it cannot see whether the callee wants to write it, which is what
/// made the shape reachable.
///
/// `is rw` parameters never reach here — the alias pre-pass has already
/// promoted their slots and validated them.
#[inline]
pub(super) fn arg_binding_value(arg: &Value) -> std::borrow::Cow<'_, Value> {
    let v = arg.unwrap_varref();
    // Binding a Raku parameter hllizes a raw `VMArray`/`VMHash` (ADR-12666).
    if v.needs_hllize_for_binding() {
        return std::borrow::Cow::Owned(v.clone().hllize_for_binding());
    }
    if v.is_hash_entry_ref_value() {
        return std::borrow::Cow::Owned(v.hash_entry_read());
    }
    if !v.is_container_ref() {
        return std::borrow::Cow::Borrowed(v);
    }
    match v.view() {
        ValueView::ContainerRef(cell) => std::borrow::Cow::Owned(cell.load()),
        _ => std::borrow::Cow::Borrowed(v),
    }
}

/// How a light call's frame begins
/// ([`Interpreter::call_compiled_function_positional_light_frame`]).
#[derive(Default)]
pub(super) struct LightEntry<'a> {
    /// `light_spec_front` has begun the call: its safepoint is done.
    pub(super) entered: bool,
    /// Where a specialized body that began the call left off.
    pub(super) spec_resume: Option<Box<super::vm_spec_run::SpecResume>>,
    /// The activation capture of the routine's code object, the frame's
    /// lexical outer (`vm_activation_light_call.rs`).
    pub(super) activation: Option<&'a crate::env::Env>,
}

impl Interpreter {
    /// Slice-taking wrapper over [`Self::call_compiled_function_positional_light_at`]
    /// for the cold call sites that already hold an owned argument vector
    /// (the OTF promotion arm and the slow `call_function` resolution path).
    /// The hot cached dispatch calls the `_at` form directly, leaving the
    /// arguments where the caller's opcodes evaluated them -- on the VM stack.
    /// The error for a positional-light arity mismatch: the general binder's
    /// run-time message, promoted to the compile-time `X::TypeCheck::Argument`
    /// only for a call site whose argument types are all static (#10640).
    ///
    /// Outlined and `#[cold]` on purpose: the message `format!` and the attribute
    /// map are dead weight on the hot path, but LLVM still reserves their stack
    /// slots in [`Interpreter::call_compiled_function_positional_light_at`]'s
    /// frame, which every recursive call touches. Keeping them out of that frame
    /// is the point — do not inline these back in.
    #[cold]
    #[inline(never)]
    fn positional_light_arity_error(
        &mut self,
        site: &crate::runtime::call_site::CallSite,
        cf: &CompiledFunction,
        func_name: &str,
        args_base: usize,
        expected: usize,
        actual: usize,
    ) -> RuntimeError {
        use crate::runtime::types::arity_message::{
            required_positionals, too_few_positionals, too_many_positionals,
        };
        // Several call sites pattern-match on these exact messages (the general
        // binder in `binding_signature.rs` produces the same two).
        let required = required_positionals(&cf.param_defs);
        let err = RuntimeError::new(if actual > expected {
            too_many_positionals(required, expected, actual)
        } else {
            too_few_positionals(required, Some(expected), actual)
        });
        let args = self.stack[args_base..].to_vec();
        self.enhance_binding_error_at_site(
            err,
            site,
            cf.package_sym(),
            func_name,
            &cf.param_defs,
            &args,
        )
    }

    /// The error for a positional-light parameter whose argument failed its
    /// type constraint: the general binder's run-time
    /// `X::TypeCheck::Binding::Parameter`, promoted to the compile-time
    /// `X::TypeCheck::Argument` only for a call site whose argument types are
    /// all static (#10640). `#[cold]` for the same reason as
    /// [`Self::positional_light_arity_error`].
    #[cold]
    #[inline(never)]
    pub(super) fn positional_light_type_error(
        &mut self,
        site: &crate::runtime::call_site::CallSite,
        cf: &CompiledFunction,
        func_name: &str,
        args_base: usize,
        param_idx: usize,
        tc: &str,
    ) -> RuntimeError {
        let pd = &cf.param_defs[param_idx];
        let val = arg_binding_value(&self.stack[args_base + param_idx]).into_owned();
        let err = self.light_param_type_failure(pd, tc, &val, func_name);
        let args = self.stack[args_base..].to_vec();
        self.enhance_binding_error_at_site(
            err,
            site,
            cf.package_sym(),
            func_name,
            &cf.param_defs,
            &args,
        )
    }

    pub(crate) fn call_compiled_function_positional_light(
        &mut self,
        cf: &CompiledFunction,
        args: &[Value],
        compiled_fns: &CompiledFns,
        (func_name, func_name_sym): (&str, Symbol),
        caller_code: Option<&CompiledCode>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        let args_base = self.stack.len();
        // Drop the synthetic callsite-line marker (see the `_at` form's
        // precondition). These callers hand over a drained argument vector that
        // still carries it; the hot cached dispatch strips it itself.
        self.stack.extend(
            args.iter()
                .filter(|v| !Self::is_callsite_line_marker(v))
                .cloned(),
        );
        self.call_compiled_function_positional_light_at(
            cf,
            args_base,
            compiled_fns,
            (func_name, func_name_sym),
            caller_code,
            site,
        )
    }

    /// Bind and run `cf` with the arguments occupying `self.stack[args_base..]`.
    /// The arguments are consumed: on every exit path (including both arity
    /// errors and a parameter type-check failure) the stack is truncated back
    /// to `args_base`.
    ///
    /// Taking the arguments in place is what removes the per-call intermediate
    /// buffer the previous `&[Value]` signature forced: the caller used to
    /// borrow a pooled `Vec`, `extend` the drained stack slots into it, and
    /// recycle it after the call, which cost a `Vec::extend_trusted` plus a
    /// second pool round-trip and drop loop on the hottest dispatch path.
    pub(super) fn call_compiled_function_positional_light_at(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
        compiled_fns: &CompiledFns,
        (func_name, func_name_sym): (&str, Symbol),
        caller_code: Option<&CompiledCode>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        self.call_compiled_function_positional_light_impl::<{ LightBindTrust::None as u8 }>(
            site,
            cf,
            args_base,
            compiled_fns,
            (func_name, func_name_sym),
            caller_code,
        )
    }

    /// [`Self::call_compiled_function_positional_light`] for a multi winner
    /// whose `where` clauses the resolution has just run: the prologue does
    /// not run them again ([`LightBindTrust::Wheres`]).
    // Cost: as `call_compiled_function_positional_light`.
    pub(super) fn call_compiled_function_positional_light_wheres_run(
        &mut self,
        cf: &CompiledFunction,
        args: &[Value],
        compiled_fns: &CompiledFns,
        (func_name, func_name_sym): (&str, Symbol),
        caller_code: Option<&CompiledCode>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        let args_base = self.stack.len();
        self.stack.extend(
            args.iter()
                .filter(|v| !Self::is_callsite_line_marker(v))
                .cloned(),
        );
        self.call_compiled_function_positional_light_impl::<{ LightBindTrust::Wheres as u8 }>(
            site,
            cf,
            args_base,
            compiled_fns,
            (func_name, func_name_sym),
            caller_code,
        )
    }

    /// [`Self::call_compiled_function_positional_light`] for a multi winner a
    /// keyed stage program picked (ADR-18580 D2): the program has already
    /// checked every parameter's nominal type and value constraint against
    /// these arguments, so the bind does not check them again (a native `int`
    /// parameter is still checked, for its coercion). Never for a plain call.
    // Cost: as `call_compiled_function_positional_light`, minus the checks.
    pub(crate) fn call_compiled_function_positional_light_verified(
        &mut self,
        cf: &CompiledFunction,
        args: &[Value],
        compiled_fns: &CompiledFns,
        (func_name, func_name_sym): (&str, Symbol),
        caller_code: Option<&CompiledCode>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        let args_base = self.stack.len();
        self.stack.extend(
            args.iter()
                .filter(|v| !Self::is_callsite_line_marker(v))
                .cloned(),
        );
        self.call_compiled_function_positional_light_impl::<{ LightBindTrust::Constraints as u8 }>(
            site,
            cf,
            args_base,
            compiled_fns,
            (func_name, func_name_sym),
            caller_code,
        )
    }

    // Cost: O(p) binds plus the body, p = parameters.
    fn call_compiled_function_positional_light_impl<const TRUST: u8>(
        &mut self,
        site: &crate::runtime::call_site::CallSite,
        cf: &CompiledFunction,
        args_base: usize,
        compiled_fns: &CompiledFns,
        (func_name, func_name_sym): (&str, Symbol),
        // ADR-0109 (#8686 Phase 2): the CALLER's own `CompiledCode` -- needed
        // only when `cf.has_rw_positional_param`, to promote a caller-lexical
        // argument to a shared `ContainerRef` cell via `capture_var_cell`,
        // which indexes the CALLER's locals by the slot its own `WrapVarRef`
        // site resolved. `None` at the one call site with no such code in
        // scope (`compile_and_call_function_def`); every dispatch site that
        // can reach a `has_rw_positional_param` routine at all is required to
        // have already refused it via `positional_light_rw_args_admitted`
        // when `caller_code` is `None` (see `is_positional_light_call_eligible`).
        caller_code: Option<&CompiledCode>,
    ) -> Result<Value, RuntimeError> {
        // A body that only computes on machine integers needs no frame.
        #[cfg(feature = "jit")]
        if !matches!(cf.code.jit.leaf.int.get(), Some(None))
            && let Some(value) = self.try_int_leaf_sub(cf, args_base)
        {
            return Ok(value);
        }
        // ADR-0100: refuse the call while there is still stack left to raise
        // with, so deep recursion becomes a catchable exception instead of a
        // guard-page abort. Same boundary as this path's `Call` GC safepoint.
        crate::guard_native_stack!(
            self,
            self.call_compiled_function_positional_light_impl::<TRUST>(
                site,
                cf,
                args_base,
                compiled_fns,
                (func_name, func_name_sym),
                caller_code,
            )
        );
        // The specializing tier's body, when the routine has one (ADR-23196
        // C1), without the frame function's own native frame: a recursion
        // through such bodies would hold one per level. A run it stopped
        // continues in the frame below.
        let mut spec_resume = None;
        let specialized = Self::sub_spec_settled(cf);
        if specialized
            && let Some(done) = self.light_spec_front::<TRUST>(
                (site, cf),
                args_base,
                (compiled_fns, func_name_sym),
                &mut spec_resume,
            )
        {
            return done;
        }
        self.call_compiled_function_positional_light_frame::<TRUST>(
            (site, cf),
            args_base,
            compiled_fns,
            (func_name, func_name_sym),
            caller_code,
            LightEntry {
                entered: specialized,
                spec_resume,
                activation: None,
            },
        )
    }

    /// The specialized body's run of a light call, with what every light call
    /// does first. `None`: the frame runs the call, from the start or from
    /// `resume`.
    // Cost: O(1) beyond the body.
    #[inline(never)]
    fn light_spec_front<const TRUST: u8>(
        &mut self,
        (site, cf): (&crate::runtime::call_site::CallSite, &CompiledFunction),
        args_base: usize,
        (compiled_fns, func_name_sym): (&CompiledFns, Symbol),
        resume: &mut Option<Box<super::vm_spec_run::SpecResume>>,
    ) -> Option<Result<Value, RuntimeError>> {
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);
        self.record_cf_deprecation(cf);
        // The defaults and `where` clauses this call has to run before the
        // body (ADR-23784 D3). The specialized body has no place for them.
        let run_wheres = TRUST == LightBindTrust::None as u8;
        if cf
            .positional_prologue()
            .runs(self.stack.len() - args_base, run_wheres)
        {
            return None;
        }
        self.try_sub_spec(
            cf,
            args_base,
            (
                compiled_fns,
                func_name_sym,
                site.static_args.value_only_result,
            ),
            resume,
        )
    }

    /// The frame of a light call, begun as `LightEntry` says.
    // Cost: O(p) binds plus the body, p = parameters.
    #[inline(never)]
    pub(super) fn call_compiled_function_positional_light_frame<const TRUST: u8>(
        &mut self,
        (site, cf): (&crate::runtime::call_site::CallSite, &CompiledFunction),
        args_base: usize,
        compiled_fns: &CompiledFns,
        (func_name, func_name_sym): (&str, Symbol),
        caller_code: Option<&CompiledCode>,
        LightEntry {
            entered,
            mut spec_resume,
            activation,
        }: LightEntry<'_>,
    ) -> Result<Value, RuntimeError> {
        // GC safepoint (§9.2a `call`): this fast path skips push_call_frame,
        // so it emits the call safepoint itself.
        if !entered {
            crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        }
        // RAII (`MarkContextGuard`,
        // `todo/deep/mark-context-flags-leak-across-live-call-boundary.md`):
        // isolate the "mark context" one-shot flag family (bind_context et
        // al.) so a caller's pending `:=` mark does not leak into this
        // callee's own vardecl/store opcodes -- restored on every exit path,
        // including a Rust panic unwind through the body loop below.
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);
        if !entered {
            self.record_cf_deprecation(cf);
        }
        // The defaults and `where` clauses this call has to run before the
        // body (ADR-23784 D3).
        let prologue = cf.positional_prologue();
        let run_wheres = TRUST == LightBindTrust::None as u8;
        let run_prologue = prologue.runs(self.stack.len() - args_base, run_wheres);
        let saved_unit = self.enter_compilation_unit(cf);
        let param_slots = cf.param_local_slots.as_ref().unwrap();
        let positional_count = param_slots.len();
        if cf.aggregate_positional_params != 0 {
            self.pack_light_slurpies(
                cf,
                args_base,
                site.static_args.bare_args.positional,
                caller_code,
            );
        }
        let actual_count = self.stack.len() - args_base;
        // PRECONDITION: `stack[args_base..]` holds arguments only. The parser
        // gives EVERY parenthesized zero-argument call a synthetic
        // `__mutsu_test_callsite_line` Pair as its sole argument
        // (`identifier_call.rs`, so `?LINE` / deprecation reporting has a line
        // to quote), and it is NOT one. Every other bind path strips it
        // (`sanitize_call_args_owned`, `peek_callsite_line`); this one never
        // did, so `sub f($a) { $a }; f(1); f().^name` bound the marker and
        // answered `Pair`. It stayed invisible while every light-eligible
        // signature was all-mandatory, because a surplus marker otherwise
        // failed the arity check; admitting optionals makes the same leak
        // reachable for a merely-omitted parameter.
        //
        // The strip lives in the two callers rather than here: the cached
        // dispatch already scans the arguments for the line and so knows
        // whether there is one to drop, and paying a per-call probe here
        // instead measured +1.3% on `bench-tak`.
        debug_assert!(
            actual_count == 0 || !Self::is_callsite_line_marker(&self.stack[self.stack.len() - 1]),
            "positional light bind saw a callsite-line marker: its caller must strip it"
        );

        // A routine the light paths may serve only at full arity
        // (`CompiledFunction::light_full_arity_only` -- an optional parameter
        // whose default the const-fill precompute could not represent) must be
        // gated by every dispatch site, because the bind below has no value to
        // give an omitted one: it would fill from `param_const_fills`, which is
        // empty for exactly these parameters, or take the arity branch and
        // report "Too few positionals" for a call the general binder defaults
        // happily. Four sites do the gating (`is_positional_light_call_eligible`
        // for the three cold ones, an inline re-check for the name-keyed cached
        // dispatch); this is where a fifth one forgetting to would show up.
        debug_assert!(
            !cf.light_full_arity_only || actual_count == positional_count,
            "a light_full_arity_only routine reached the light bind at {actual_count} of \
             {positional_count} positionals: its dispatch site did not gate on arity"
        );
        // ADR-0109 (#8686 Phase 2): every dispatch site is required to have
        // already refused a `has_rw_positional_param` routine when it has no
        // caller code to alias with (see `caller_code`'s own doc comment).
        debug_assert!(
            !cf.has_rw_positional_param || caller_code.is_some(),
            "a has_rw_positional_param routine reached the light bind with no caller_code: \
             its dispatch site did not gate on positional_light_rw_args_admitted"
        );

        // A positional-light-eligible signature is either all-mandatory or a
        // mandatory prefix followed by parameters the precompute reduced to a
        // constant fill (`light_required_positionals`; no slurpy either way --
        // see `is_positional_light_call_eligible`). A call short of the
        // mandatory prefix is a "too few positionals" arity error; one short
        // only of the fillable suffix binds the constants below. Report the
        // error as a typed X::TypeCheck::Argument carrying
        // objname/signature/arguments, matching the interpreter path -- and
        // count `positional_count`, not the prefix, in its message, exactly as
        // the general binder does.
        //
        // Nested under one `!=` so a call that supplies every parameter -- the
        // overwhelmingly common shape, and the whole of `bench-fib`/`bench-tak`
        // -- never loads `light_required_positionals` at all. Checking the
        // prefix unconditionally instead measured +0.4% on those two.
        if actual_count != positional_count {
            // `is_positional_light_call_eligible` guarantees no slurpy param
            // exists on this signature, so a surplus argument is always an
            // arity error, never a legitimate slurpy catch-all
            // (`todo/tickets/fast-binder-skips-too-many-positionals-check.md`).
            // Report it the same way the general binder does
            // (`binding_signature.rs`'s "Too many positionals passed" check) --
            // several call sites pattern-match on this exact message.
            let too_many = actual_count > positional_count;
            let required_count = cf.light_required_positionals.unwrap_or(positional_count);
            if too_many || actual_count < required_count {
                self.current_unit = saved_unit;
                let err = self.positional_light_arity_error(
                    site,
                    cf,
                    func_name,
                    args_base,
                    positional_count,
                    actual_count,
                );
                self.stack.truncate(args_base);
                // A slot-only parameter that was not mirrored into `env` is not recorded
                // here: a reader of this frame by name is reached through
                // `push_caller_env`, which copies the live frame's slot-only locals,
                // parameters included, when the call is made (#15048).
                return Err(err);
            }
        }

        // ADR-0109 (#8686 Phase 2): promote every `is rw` positional
        // argument to a shared `ContainerRef` cell HERE, while `self.locals`
        // still denotes the CALLER's frame -- `capture_var_cell` resolves
        // its `name`/`slot_hint` against `caller_code.locals`, which are the
        // CALLER's own local slots. Running this after the frame push below
        // would index the wrong frame entirely (the callee's, just opened).
        // `positional_light_rw_args_admitted` (checked by every dispatch
        // site before this function is ever called) already guarantees:
        // every `is rw` parameter's argument is present, is either a plain
        // lexical/assignment `VarRef` with a resolvable caller slot or an
        // already-boxed cell relayed from an outer `is rw` parameter, and --
        // for a native `int` parameter -- needs no `Bool`/`BigInt` coercion.
        // So this loop only ever promotes; it never has to reject or coerce.
        if cf.has_rw_positional_param
            && let Err(e) =
                self.promote_light_rw_args(cf, args_base, actual_count, caller_code, func_name)
        {
            self.current_unit = saved_unit;
            self.stack.truncate(args_base);
            return Err(e);
        }

        // A sigilless `\x` parameter binds its argument as a read-only term or
        // through a shared cell (`vm_call_light_sigilless.rs`). Like the `is rw`
        // pre-pass above, a promotion indexes the CALLER's locals, so it runs
        // before the frame push below.
        let sigilless_bits = if cf.has_sigilless_positional_param {
            match self.bind_light_sigilless_args(
                cf,
                args_base,
                actual_count,
                caller_code,
                func_name,
            ) {
                Ok(bits) => bits,
                Err(e) => {
                    self.current_unit = saved_unit;
                    self.stack.truncate(args_base);
                    return Err(e);
                }
            }
        } else {
            super::vm_call_light_sigilless::LightSigillessBits::default()
        };
        // The values the topic parameters were bound to, for the exit's
        // writeback (`write_back_light_sigilless_topics`).
        let sigilless_topic_bound: Vec<Value> = if sigilless_bits.topic != 0 {
            self.stack[args_base..args_base + actual_count].to_vec()
        } else {
            Vec::new()
        };
        let sigilless_writable = sigilless_bits.writable;

        // Open the callee's frame at its real size in one step: sizing it later
        // (an empty `push_frame` plus a `refill_slots`) cost a second
        // out-of-line `Vec::resize` per call. Nothing between here and the
        // parameter bind (aside from the `is rw` alias pre-pass just above,
        // which runs before this point precisely because it still needs the
        // CALLER's frame) reads `self.locals`.
        //
        // Unless the parameters *are* the frame (`params_fill_frame`), in which
        // case open it empty and let the bind loop push them in order: filling
        // `n` slots with `Nil` only to overwrite all `n` is one write per slot
        // too many, and the fill is an out-of-line `Vec::resize` call that this
        // skips entirely. The seed loop below has nothing to do in that case by
        // construction — every local is a parameter, and it skips those.
        let num_locals = cf.code.locals.len();
        let params_fill_frame = cf.params_fill_frame;
        let saved_locals_base =
            self.locals
                .push_frame(if params_fill_frame { 0 } else { num_locals });
        // ADR-20111: the site's result is an argument of the enclosing call,
        // so a parameter this body returns bare may owe its Scalar instead.
        if site.static_args.owed_arg_result {
            self.locals
                .owed_mut()
                .owe_result_of(Arc::as_ptr(&cf.code) as usize);
        }
        // Isolate the caller's loop-body-local declaration scope (mirrors
        // `call_compiled_function` in vm_call_fast.rs). This fast path bypasses
        // `push_call_frame`/`run()`, so without clearing these a callee's
        // body-local `my $x` — e.g. a recursive call from inside the caller's
        // `while`/`for` loop — would register in the *caller's* active loop-local
        // scope and be restored (clobbered) at the caller's loop exit. Repro:
        // `sub f($n){ my $r=0; my @w=(1,); while @w.splice { f($n-1) if $n>0; $r+=10 }; $r }`
        // returned 0 instead of 10. Restored on every exit path.
        let saved_loop_local_vars = self.topic_state.loop_local_vars.push_frame();
        let saved_loop_local_saved_env = self.topic_state.loop_local_saved_env.push_frame();
        // ADR-0023: isolate the caller's active-loop-param stack the same way
        // (mirrors vm_call_fast.rs) — this path also bypasses
        // `with_nested_registers`.
        let saved_active_loop_param_names = self.topic_state.active_loop_param_names.push_frame();
        let saved_active_loop_rw_param_names =
            self.topic_state.active_loop_rw_param_names.push_frame();
        // Isolate the caller's block-scope `my`-declaration tracking (mirrors the
        // loop-local isolation above). Without this, the callee's routine-level
        // `my $x` — which runs before the callee enters any of its own blocks —
        // registers in the *caller's* active `BlockScope` frame and gets reverted
        // to the pre-block value at the caller's block exit. Repro:
        // `sub f($n){ my $r=0; { $r=10; f($n-1) if $n>0 }; $r }` returned 0.
        let saved_block_declared_vars = self.lexicals.block_declared_vars.push_frame();
        // `:=` / sigilless bind pairs are per-frame slot indices: a callee's
        // pairs must neither see the caller's nor outlive the call (they
        // accumulated once per call and made every later store scan them).
        let mut saved_local_bind_pairs = std::mem::take(&mut self.local_bind_pairs);

        // Scoped-overlay (docs/vm-dual-store.md Slice 6): install an empty
        // born-owned overlay over the caller. Param / local env writes land in a
        // fresh map and are discarded by dropping the overlay on return (for
        // callee-local names) or merged overlay-only (for captured-outer writes).
        // This replaces the previous name-keyed save/restore juggling
        // (saved_env_locals / saved_param_env) with a single O(callee-writes)
        // merge -- the function's own params/locals never pollute the caller env.
        //
        // Frame reuse (ADR-0004 J4d): when the caller's live env is itself a
        // scoped child whose overlay is still the process-shared empty
        // singleton, a fresh scoped child over it would be observationally
        // identical (an empty overlay is invisible to lookups; both read
        // through the same parent chain at the same depth), so keep the
        // caller's env in place — the clone + scoped_child + drop round-trip
        // was ~8 `lock inc/dec`s per call, ~15% of fib(28) with the JIT on.
        // Soundness rests on a dynamic latch, not on any static "the body
        // never writes env" claim (that shortcut was rejected in slice 3):
        // the shared singleton doubles as a write detector — the body's first
        // by-name write un-shares it via `cow_mut`'s CoW (or sets a
        // tombstone), and the unwind arm below detects that and replays the
        // scoped-overlay return merge in place.
        // A routine whose frame skips its callers for a lexical (ADR-12529
        // phase 3) marks its own root. It reuses the caller's env only when
        // that is itself such an empty frame, which sees exactly the same
        // program scope past it -- unless it hides names of that scope
        // (`hide_unit_names_from_frame`), which needs a root of its own.
        let outer_is_unit = cf.code.links_frame_to_unit();
        // A body that touches `$/`, `$!` or `$_` reuses only a frame that
        // owns them, so they are never another frame's (`env::routine_owned`).
        let owns_state = cf.code.uses_routine_state || (cf.code.reads_topic && cf.code.is_routine);
        // A closure the body creates captures up to its frame root, so a body
        // with closures always gets a root of its own (#17497).
        // A caller-frame reader (`CALLER::CALLER::`) in code this routine
        // calls counts this call as a frame (`push_light_call_caller_frame`).
        let pushed_caller_frame = self.push_light_call_caller_frame(saved_locals_base.base());
        let caller_env = if activation.is_none()
            && self.env().overlay_is_shared_empty()
            && !crate::vm::vm_light_closure_frame::light_body_needs_own_frame(cf)
            && (!outer_is_unit
                || (self.env().is_empty_unit_frame()
                    && cf.code.unit_hidden_lexicals.is_none()
                    && self.env().outer_is_foreign_unit()
                        == self.module.code_is_foreign_unit(&cf.code)))
            && (!owns_state || self.env().owns_routine_state())
        {
            None
        } else {
            let parent = self.env().clone();
            let mut frame = crate::env::Env::scoped_child(parent);
            if cf.code.is_routine {
                frame.mark_owns_routine_state();
            }
            Some(std::mem::replace(self.env_mut(), frame))
        };
        // The declaring activation is this frame's lexical outer: linked for
        // the whole call, since no argument here is bound by its source name.
        if let Some(capture) = activation {
            self.env_mut().set_capture_fallback(capture.capture_view());
            self.env_mut().link_static_outer_to_unit(true, true, None);
        }
        // A closure the body creates may `return` from this routine: like the
        // full call path, the frame names the routine it belongs to, which is
        // what the closure's `return` targets (#17497).
        self.name_light_closure_frame(cf, func_name_sym);

        // Read-through to the caller (parent tier) for the initial value of a
        // local that shadows a same-named caller variable, matching the prior
        // env().get() semantics. `locals_sym` is `locals` pre-interned at
        // finalize(), so the seed loop hashes a `u32` per local instead of
        // re-interning the name string on every call. Param slots are skipped
        // (J4d): the bind loop below overwrites them unconditionally (the
        // arity check already returned on a shortfall), so seeding them is a
        // wasted overlay-chain walk per call — for an all-params body like
        // `fib` the whole seed disappears.
        //
        // A frame linked to the program scope (ADR-12529) seeds through its
        // link: a local is never one of its callers' variables, so a caller's
        // same-named lexical must not reach it (#12478). The mark is lifted
        // again for the binder, which resolves the arguments' source
        // variables in the caller.
        let link_to_unit = outer_is_unit && caller_env.is_some() && activation.is_none();
        let seed_through_link = !params_fill_frame && link_to_unit;
        if seed_through_link {
            if self.module.code_is_foreign_unit(&cf.code) {
                self.env_mut().mark_outer_is_foreign_unit();
            } else {
                self.env_mut().mark_outer_is_unit();
            }
        }
        if params_fill_frame {
            // Every local is a parameter, so both arms below would skip every
            // slot. Not entering them also means the frame may still be empty.
        } else if cf.code.locals_sym.len() == num_locals {
            for (i, sym) in cf.code.locals_sym.iter().enumerate() {
                if param_slots.contains(&i)
                    || cf.code.is_fresh_local(i)
                    || crate::vm::vm_call_state_seed::is_state_slot(&cf.code, i)
                {
                    continue;
                }
                if let Some(val) = self.env().get_sym(*sym) {
                    self.locals[i] = val.clone();
                }
            }
        } else {
            // Hand-built chunk with no pre-interned locals: resolve by name.
            for (i, local_name) in cf.code.locals.iter().enumerate() {
                if param_slots.contains(&i) {
                    continue;
                }
                if let Some(val) = self.env().get(local_name) {
                    self.locals[i] = val.clone();
                }
            }
        }
        if seed_through_link {
            self.env_mut().unmark_outer_is_unit();
        }

        // RAII (`ReadonlyFrameGuard`,
        // `news/2026-08/readonly-param-mark-panic-unwind-raii-guard.md`):
        // this fast path bypasses `push_call_frame`, so the readonly scope
        // opened for this call's parameters is invisible to
        // `recover_call_frames_after_panic` -- a plain `exit_readonly_frame`
        // statement near this function's end would be skipped by a Rust
        // panic unwinding through the body loop below, permanently leaving
        // the parameter's bare name readonly. The guard closes the scope on
        // every exit path, including that unwind.
        let _readonly_guard = crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(self);
        // A routine gets a fresh, writable `$_` — it does NOT inherit the
        // caller's topic, so a caller `given`/`with`/`for` that marked `_`
        // readonly (a literal/read-only topic) must not leak that mark into this
        // routine's `$_` (`given 'x' { f() }` where `sub f { $_ = ... }` must
        // not hit "Cannot assign to a readonly variable (_)"). Clear it here —
        // journaled by the readonly frame, so it is restored on return — before
        // the param loop below, which re-marks `_` if the routine has an
        // explicit (readonly) `$_` parameter.
        //
        // A body that never names `$_` cannot observe the mark, and the
        // readonly frame restores it on return, so the unmark (and its journal
        // replay on every call from inside a caller's `for`) is skipped there
        // (#12526).
        if cf.code.is_routine && (cf.code.reads_topic || cf.code.mirrors_all_params()) {
            self.lexicals.unmark_readonly_topic();
        }
        // Bind params to slots. Also write the param into the overlay when a
        // name-based reader needs it (reflective access anywhere / GetGlobal /
        // closure capture via needs_env_sync), or when it is `Nil` (the GetLocal
        // handler treats a `Nil` slot as possibly-undeclared and verifies via
        // env.contains_key). The overlay write is born-owned (no caller-env fork)
        // and is dropped on return, so no per-param save/restore is needed.
        let write_all_params = cf.code.mirrors_all_params();
        // Type-check the constrained parameters FIRST, against the arguments as
        // they still sit untouched on the stack. Running the checks up front is
        // what lets the bind loop below move each argument out of its stack slot
        // instead of cloning it: a failure reported from here still sees the
        // complete, unmodified argument list for `X::TypeCheck::Argument`'s
        // `arguments` attribute. Only the failing index is remembered, so the
        // borrow of `self.stack` ends before the `&mut self` rollback runs.
        let mut type_failure: Option<usize> = None;
        // Set only for a `NativeInt` (native `int`) param whose value shape
        // passed the check below but whose actual coercion then failed (an
        // out-of-range `BigInt` -- `wrap_native_int_for_binding` mirrors the
        // general binder's own `X::AdHoc`-style overflow message exactly,
        // #8686 Phase 0). When set, this is the real error to raise instead
        // of the generic `positional_light_type_error` built from
        // `type_failure` below.
        let mut native_coerce_err: Option<RuntimeError> = None;
        for param_idx in 0..positional_count.min(actual_count) {
            // ADR-0109 (#8686 Phase 2): an `is rw` parameter's stack slot was
            // already promoted to a shared `ContainerRef` cell by the alias
            // pre-pass above -- it is no longer the `VarRef`-wrapped
            // original value this loop's checks expect to unwrap, and
            // `positional_light_rw_args_admitted` already validated whatever
            // this parameter's declared type requires (including, for a
            // native `int`, that no coercion is needed). Nothing left here
            // to check.
            if cf.has_rw_positional_param
                && cf.param_defs[param_idx].traits.iter().any(|t| t == "rw")
            {
                continue;
            }
            // A keyed stage program already checked this parameter
            // (ADR-18580 D2); a native `int` still goes through for its coercion.
            if TRUST == LightBindTrust::Constraints as u8
                && !cf.param_defs[param_idx]
                    .type_constraint
                    .as_deref()
                    .is_some_and(crate::runtime::native_types::is_native_int_type)
            {
                continue;
            }
            // `param_fast_types` classified every constraint at registration
            // time; `None` means the precompute never ran (a hand-built chunk),
            // which falls back to matching the constraint string per call.
            let is_native_int;
            let ok = match cf.param_fast_types.get(param_idx) {
                Some(crate::opcode::FastParamCheck::Unconstrained) => continue,
                Some(crate::opcode::FastParamCheck::RequiresAny) => {
                    is_native_int = false;
                    let val = arg_binding_value(&self.stack[args_base + param_idx]).into_owned();
                    self.light_arg_is_any(&val)
                }
                Some(crate::opcode::FastParamCheck::ImplicitCallable) => {
                    is_native_int = false;
                    let val = arg_binding_value(&self.stack[args_base + param_idx]).into_owned();
                    self.type_matches_value("Callable", &val)
                }
                // A user type: every way onto this path checked it already,
                // from the routine's parameter type cache and the instance
                // memo (`light_nominal_args_admitted`, ADR-22584 §2.4). A
                // debug build checks it again.
                Some(crate::opcode::FastParamCheck::Nominal { .. }) => {
                    #[cfg(debug_assertions)]
                    {
                        let val =
                            arg_binding_value(&self.stack[args_base + param_idx]).into_owned();
                        debug_assert!(
                            matches!(
                                self.light_nominal_param_check(cf, param_idx, &val),
                                Ok(true)
                            ),
                            "ADR-22584: a user-typed parameter reached the light bind unchecked"
                        );
                    }
                    continue;
                }
                Some(&crate::opcode::FastParamCheck::Fast {
                    kind,
                    name_sym,
                    smiley,
                }) => {
                    is_native_int = matches!(
                        kind,
                        crate::opcode::FastParamType::NativeInt
                            | crate::opcode::FastParamType::NativeIntSized
                    );
                    let val = arg_binding_value(&self.stack[args_base + param_idx]);
                    // A native parameter binds the bare value: an itemized
                    // argument (`my $ = 200`) is checked as what it holds (#9533).
                    let val = if is_native_int {
                        val.descalarize()
                    } else {
                        &*val
                    };
                    let nominal = if self.types.core_scalar_name_subset
                        && self.core_name_subset_applies(name_sym.as_str())
                    {
                        // A subset this unit declared under the core name
                        // (`subset Int of Any where ...`): its `where`
                        // decides, not the value's tag (#19031). The smiley
                        // is still applied below.
                        let val = val.clone();
                        self.type_matches_value(name_sym.as_str(), &val)
                    } else if kind.interp_assisted()
                        || matches!(val.view(), ValueView::Instance { .. })
                        // A native parameter refuses every type object.
                        || (matches!(val.view(), ValueView::Package(_))
                            && !matches!(
                                kind,
                                crate::opcode::FastParamType::NativeInt
                                    | crate::opcode::FastParamType::NativeIntSized
                                    | crate::opcode::FastParamType::NativeStr
                                    | crate::opcode::FastParamType::NativeNum
                            ))
                    {
                        // The type matcher needs `&mut self`; only a `UInt`
                        // constraint, an object or a type object (a user
                        // type that `is Int`, NativeCall's `size_t`) can
                        // reach it.
                        let val = val.clone();
                        self.light_param_type_check(&val, kind, name_sym)
                    } else {
                        fast_type_check_tagged(val, kind, name_sym)
                    };
                    match smiley {
                        Some(smiley) if nominal => {
                            let val = arg_binding_value(&self.stack[args_base + param_idx]);
                            light_param_smiley_admits(&val, smiley)
                        }
                        _ => nominal,
                    }
                }
                None => {
                    let Some(tc) = cf.param_defs[param_idx].type_constraint.as_ref() else {
                        continue;
                    };
                    is_native_int = crate::runtime::native_types::is_native_int_type(tc);
                    let val = arg_binding_value(&self.stack[args_base + param_idx]);
                    let val = if is_native_int {
                        val.descalarize()
                    } else {
                        &*val
                    };
                    if tc == "UInt" {
                        let val = val.clone();
                        self.light_type_check_by_name(&val, tc)
                    } else {
                        fast_type_check(val, tc)
                    }
                }
            };
            // A native parameter takes the native value an object boxes.
            let ok = ok || self.unbox_light_argument(cf, args_base + param_idx, param_idx);
            if ok && is_native_int {
                // The check above admitted only `Int`/`BigInt`/`Bool` for a
                // `NativeInt` param, so this reuses the exact same
                // Bool-unbox/range-check/wrap the general binder applies to
                // a native `int` parameter -- the only way it can still fail
                // here is a `BigInt` outside `int`'s i64 range.
                // Under the parameter's own spelling: a sized type
                // (`uint32`, #9506) wraps to its width exactly as the
                // general binder does.
                let val = arg_binding_value(&self.stack[args_base + param_idx]).into_owned();
                let tc = cf.param_defs[param_idx]
                    .type_constraint
                    .as_deref()
                    .unwrap_or("int");
                match crate::runtime::types::wrap_native_int_for_binding(self, tc, val) {
                    Ok(coerced) => self.stack[args_base + param_idx] = coerced,
                    Err(e) => {
                        native_coerce_err = Some(e);
                        type_failure = Some(param_idx);
                        break;
                    }
                }
                continue;
            }
            if !ok {
                type_failure = Some(param_idx);
                break;
            }
        }
        if let Some(param_idx) = type_failure {
            // An untyped `&c` failed its implicit `Callable` constraint, any
            // other untyped parameter its implicit `Any`.
            let pd = &cf.param_defs[param_idx];
            let tc = pd
                .type_constraint
                .as_deref()
                .unwrap_or(if pd.name.starts_with('&') {
                    "Callable"
                } else {
                    "Any"
                });
            // (Readonly scope closed by `_readonly_guard`'s `Drop`.)
            match caller_env {
                Some(caller_env) => self.set_env(caller_env),
                // Reused frame: drop every by-name write made since
                // entry (the overlay was the shared empty singleton, so
                // all surviving entries are this call's param binds) —
                // the same wholesale discard the swap path gets from
                // dropping the scoped overlay.
                None => {
                    if !self.env().overlay_is_shared_empty() {
                        self.env_mut().retain_overlay(|_, _| false);
                    }
                }
            }
            self.locals.pop_frame(saved_locals_base);
            self.topic_state
                .loop_local_vars
                .pop_frame(saved_loop_local_vars);
            self.topic_state
                .loop_local_saved_env
                .pop_frame(saved_loop_local_saved_env);
            self.topic_state
                .active_loop_param_names
                .pop_frame(saved_active_loop_param_names);
            self.topic_state
                .active_loop_rw_param_names
                .pop_frame(saved_active_loop_rw_param_names);
            self.lexicals
                .block_declared_vars
                .pop_frame(saved_block_declared_vars);
            self.local_bind_pairs = std::mem::take(&mut saved_local_bind_pairs);
            self.current_unit = saved_unit;
            // An earlier parameter's default or `where` runs before this
            // check is reached: the general binder does both in order. Nothing
            // has run yet and the arguments are still whole.
            if run_prologue && prologue.runs_before(param_idx, actual_count, run_wheres) {
                self.pop_light_call_caller_frame(pushed_caller_frame);
                return self.rebind_light_call_generally(
                    cf,
                    args_base,
                    compiled_fns,
                    func_name_sym,
                    site,
                    run_wheres,
                );
            }
            let err = match native_coerce_err {
                Some(e) => e,
                None => self.light_param_error(site, cf, func_name, args_base, param_idx, tc),
            };
            self.stack.truncate(args_base);
            self.pop_light_call_caller_frame(pushed_caller_frame);
            return Err(err);
        }
        // Whether the site reads the result only for its value, kept for
        // this call's routine frame (#20099). Read before the binding below,
        // which may run code (a `where` clause) that must not see it.
        let value_only_result = site.static_args.value_only_result;
        // The binding is done: the call site's `static_arg_types` must not
        // reach a call the body makes through a route that publishes none.
        for (param_idx, slot) in param_slots.iter().enumerate() {
            let is_rw_param = cf.has_rw_positional_param
                && param_idx < actual_count
                && cf.param_defs[param_idx].traits.iter().any(|t| t == "rw");
            let val = if is_rw_param {
                // Already promoted to a shared `ContainerRef` cell by the
                // alias pre-pass above (ADR-0109) -- take it verbatim. No
                // itemization (a cell IS the lvalue location already) and no
                // native coercion (declined by admission for any argument
                // that would have needed one).
                std::mem::replace(&mut self.stack[args_base + param_idx], Value::NIL)
            } else if param_idx < actual_count {
                // Move the argument out of its stack slot (the slots are
                // discarded by the `truncate` below, so nothing observes the
                // `Nil` left behind) rather than cloning it and dropping the
                // original.
                let val = std::mem::replace(&mut self.stack[args_base + param_idx], Value::NIL);
                // A plain `@x`/`%x` (the only `@`/`%` shape eligibility lets
                // through, with an untyped Array/Hash argument) binds the
                // caller's container itself, de-itemized like the general
                // binder's `@`/`%` bind.
                if cf.aggregate_positional_params != 0
                    && cf.param_defs[param_idx].name.starts_with(['@', '%'])
                {
                    // The caller's variable, when the argument names one
                    // (not an element of one): the container's `.VAR.name`.
                    let source = val
                        .as_varref()
                        .filter(|(_, _, index)| index.is_none())
                        .map(|(name, _, _)| name);
                    let val = crate::runtime::types::unwrap_varref_value(val);
                    let mut val = val.deitemize_for_sigil_bind();
                    let name = &cf.param_defs[param_idx].name;
                    let sym = match cf.param_name_syms.get(param_idx) {
                        Some(&sym) => sym,
                        None => Symbol::intern(name),
                    };
                    self.bind_light_aggregate_constraint(name, sym, &val);
                    val.name_attribute_container(source.map(|s| s.as_str()));
                    val
                } else {
                    let mut val = crate::runtime::types::unwrap_varref_value(val);
                    // `f(|@a)` hands over the container of an element that is
                    // bound to one (`@a[0] := $v`), and every element's to a
                    // routine that binds one; this parameter takes the value.
                    if val.is_container_ref() && cf.param_defs[param_idx].binds_scalar_value() {
                        val = val.into_deref();
                    } else if val.is_hash_entry_ref_value()
                        && cf.param_defs[param_idx].binds_scalar_value()
                    {
                        // A variable bound to a missing element (#24468).
                        val = val.hash_entry_read();
                    }
                    // Whether this parameter itemizes its bound value depends
                    // only on its declaration, so it was settled at
                    // registration time (`param_itemize_on_bind`). Re-deriving
                    // it per bind scanned the parameter's `traits:
                    // Vec<String>` twice with string compares.
                    self.bind_itemize_param(cf, param_idx, val)
                }
            } else {
                // Omitted: bind the constant the precompute reduced this
                // parameter's default (or bare `?`) to. `required_count` above
                // already rejected a call short of the mandatory prefix, and
                // eligibility guarantees a fill exists for every parameter past
                // it, so the `unwrap_or` is unreachable in practice and simply
                // keeps a hand-built chunk binding what it used to.
                //
                // No type check: the fill was verified against this parameter's
                // own constraint once, at precompute time.
                match cf.param_const_fills.get(param_idx).and_then(|v| v.clone()) {
                    Some(v) => v,
                    // The prologue evaluates the default: a seed until then.
                    None if run_prologue => Value::NIL,
                    None => {
                        // The sized-frame path leaves this slot at the `Nil` the
                        // frame was filled with. The push path has to push that
                        // `Nil` explicitly, or every later parameter lands one
                        // slot low.
                        if params_fill_frame {
                            self.locals.put_param_slot(true, *slot, Value::NIL);
                        }
                        continue;
                    }
                }
            };
            let param_name = &cf.param_defs[param_idx].name;
            // A plain `@x`/`%x` is mirrored like a scalar: only when the body
            // reads it by name, which includes a method call on it (`@a.push`)
            // and a named element store (`compute_needs_env_sync`, #12526).
            let needs_env = write_all_params
                || val.is_nil()
                || (run_prologue
                    && (param_idx >= 64 || prologue.reads_params & (1 << param_idx) != 0))
                || cf.code.needs_env_sync.get(*slot).copied().unwrap_or(true);
            if needs_env {
                // The env mirror is keyed by the pre-interned param name
                // (`param_name_syms`), so this costs neither a `String`
                // clone nor a re-intern of the name on every call. The
                // key-shape bookkeeping `Env::insert` would have done is
                // still performed, on a borrow.
                crate::env::note_env_key(param_name);
                self.locals
                    .put_param_slot(params_fill_frame, *slot, val.clone());
                match cf.param_name_syms.get(param_idx) {
                    Some(sym) => self.env_mut().insert_sym(*sym, val),
                    None => self.env_mut().insert(param_name.clone(), val),
                };
            } else {
                // No env mirror: move the bound value straight into the
                // slot instead of cloning it and dropping the original.
                self.locals.put_param_slot(params_fill_frame, *slot, val);
            }
            // A native `int`/`str`/`num` parameter's "nativeness" is tracked
            // as env-scoped `__mutsu_type::name` metadata (consulted by
            // `~~ int`/introspection inside the body), not by the bound
            // value's own runtime shape -- the general binder registers this
            // for every typed parameter via `bind_param_type_constraint_sym`,
            // and this fast path must do the same for a `NativeInt`/
            // `NativeStr`/`NativeNum` param or `sub f(int $x) { $x ~~ int }`
            // silently loses its `True` inside the body (#8686 Phase 0,
            // `t/nativecall/native-value-smartmatch.t` subtest 25). Plain
            // `Int`/`Str`/`Num`/... need no such write: their declared type
            // IS their runtime shape, so `~~` answers correctly with no
            // per-call bookkeeping at all -- this cost is specific to the
            // three native spellings.
            //
            // Gated on `mentions_native_scalar_type_name`: this env write
            // forces a full env deep-copy on every call (measured via
            // `MUTSU_VM_STATS=1`), which would erase most of the point of
            // putting native params on the fast path at all for a body that
            // never actually introspects one -- see that field's doc comment.
            if cf.code.mentions_native_scalar_type_name
                && let Some(&crate::opcode::FastParamCheck::Fast { kind, .. }) =
                    cf.param_fast_types.get(param_idx)
            {
                use crate::opcode::FastParamType as T;
                let native_base = match kind {
                    T::NativeInt => Some("int"),
                    T::NativeStr => Some("str"),
                    T::NativeNum => Some("num"),
                    T::NativeIntSized => cf.param_defs[param_idx].type_constraint.as_deref(),
                    _ => None,
                };
                if let Some(base) = native_base {
                    let name_sym = match cf.param_name_syms.get(param_idx) {
                        Some(&sym) => sym,
                        None => Symbol::intern(param_name),
                    };
                    self.bind_param_type_constraint_sym(param_name, name_sym, Some(base));
                }
            }
            // An `is rw` parameter must stay writable -- the body assigns
            // through it by design (`$pos = $pos + 1`) -- mirroring the
            // general binder's own "readonly unless is rw/is copy/is raw"
            // rule (`binding_signature.rs`). It is not enough to simply skip
            // marking it here: the readonly set is keyed by bare NAME and
            // shared across frames, so an outer routine's own same-named
            // readonly parameter (`sub bump($x is rw) {...}` called from
            // `sub via($x) { ... bump($y) }` when `$y` happens to be named
            // `$x` in a DIFFERENT frame further up the call chain -- or, as
            // pinned by `t/io/copy-param-shadows-caller-readonly.t`, `via`'s
            // OWN readonly `$x` leaking into `bump`'s writable `$x` of the
            // same name) would otherwise still be marked when this frame's
            // own mark is merely withheld. Explicitly unmark it instead, the
            // same way the general binder's `check_and_bind_signature` does;
            // the surrounding call path restores whatever was marked before
            // this call once it returns.
            //
            // A plain `@x`/`%x` stays writable for the same reason: it is the
            // caller's container, which the body may store into (`%h<k> = v`,
            // `@a = ...`), and the general binder never marks one readonly.
            let is_copy_param = cf.has_copy_positional_param
                && cf.param_defs[param_idx].traits.iter().any(|t| t == "copy");
            // A writable parameter owns its name's type metadata, as the
            // general binder makes it: a typed one registers its constraint
            // (so a store into the copy is checked), and an untyped one drops
            // an inherited same-named caller constraint (`Mu $got is copy`
            // under a caller's `Seq:D $got`). Only a name that could have
            // metadata needs the write.
            if is_copy_param {
                let name_sym = match cf.param_name_syms.get(param_idx) {
                    Some(&sym) => sym,
                    None => Symbol::intern(param_name),
                };
                let constraint = self.param_container_type(&cf.param_defs[param_idx]);
                if constraint.is_some()
                    || crate::runtime::runtime_var_meta::env_type_constraint_seen_for(name_sym)
                {
                    self.bind_param_type_constraint_sym(
                        param_name,
                        name_sym,
                        constraint.as_deref(),
                    );
                }
            }
            // A sigilless parameter's mutability lives in its env marks, as
            // the general binder records it, not in the readonly-name set.
            if cf.has_sigilless_positional_param && cf.param_defs[param_idx].sigilless {
                let storage_sym = match cf.param_name_syms.get(param_idx) {
                    Some(&sym) => sym,
                    None => Symbol::intern(&cf.param_defs[param_idx].storage_name()),
                };
                let writable =
                    param_idx < actual_count && sigilless_writable & (1 << param_idx) != 0;
                // A slot only the body's own ops can name keeps its verdict
                // in the frame's record, not in an env marker (#19455).
                if !needs_env
                    && cf.code.lean_sigilless_param_slot(*slot)
                    && self.record_sigilless_slot_verdict(&cf.code, *slot, !writable)
                {
                    self.unshadow_light_sigilless_alias(storage_sym);
                    continue;
                }
                self.mark_light_sigilless_param(storage_sym, writable);
                continue;
            }
            let writable = is_rw_param
                || is_copy_param
                || (cf.aggregate_positional_params != 0 && param_name.starts_with(['@', '%']));
            match cf.param_name_syms.get(param_idx) {
                Some(sym) if writable => self.lexicals.unmark_readonly_sym(*sym),
                Some(sym) => self
                    .lexicals
                    .mark_readonly_sym_with(*sym, self.compiled_param_readonly_kind(cf, param_idx)),
                None if writable => self
                    .lexicals
                    .unmark_readonly(&cf.param_defs[param_idx].name),
                None => self.lexicals.mark_readonly_with(
                    &cf.param_defs[param_idx].name,
                    self.compiled_param_readonly_kind(cf, param_idx),
                ),
            }
        }
        // The arguments are consumed: drop their (now `Nil`) stack slots so the
        // body runs with the same stack depth the caller's drain used to leave
        // behind. Every early return above truncates for the same reason.
        self.stack.truncate(args_base);
        // Bind-time param values that a name-based reader can observe were
        // already written into the (born-owned) overlay env above when
        // `needs_env` held. A slot-only param (read solely via GetLocal) never
        // reaches env, so no env mirror is needed here. The bind value is already
        // coherent; any later reassignment in the body writes through to env via
        // the SetLocal path (`flush_local_to_env`).

        // Raku: a routine gets its own `$_` initialized to `(Any)` — it does NOT
        // inherit the caller's topic. The frame root owns it
        // (`env::routine_owned`, and the frame-reuse check above), so a by-name
        // read answers `Any` without an env write; only a local slot standing
        // for `$_` needs the value. An explicit `$_` parameter (bound above)
        // owns `$_`, so skip when one is present.
        if cf.code.reads_topic
            && cf.code.is_routine
            && !cf.param_defs.iter().any(|pd| pd.name == "_")
            && let Some(slot) = cf.code.locals.iter().position(|n| n == "_")
        {
            self.locals[slot] = Value::package(crate::symbol::wk::any());
        }

        let saved_stack_depth = self.stack.len();
        let let_mark = self.control.let_saves_len();
        // This path skips push_caller_env, so roll back the line the callee
        // body's ops advanced to manually (env-based ?LINE got this for free
        // from the overlay drop).
        let saved_line = self.cur_source_line;
        // Run the body under the routine's declaring package (set after the
        // arity/type-check early returns above, which run under the caller's
        // package). Restored after the env merge below.
        let saved_package = self.enter_routine_package(cf);

        // Lexical pragmas (`use fatal`, `use strict`, `use MONKEY-TYPING`,
        // `use newline`) are scoped to the compilation unit where they appear.
        // Save and restore around the body so callee's `use fatal` never leaks.
        let saved_pragmas = self.save_pragma_state();
        // #9521: initialise from the callee's OWN declaration-site pragma
        // state -- see `call_compiled_function_fast`'s identical comment.
        self.module.lexical_fatal_mode = cf.captured_fatal_mode;

        // Push a routine frame for the body's duration so `routine_stack`
        // consumers (`enclosing_routine_exists()`, `CALLER::`,
        // `caller_frame_package()`, backtraces) see this call -- mirroring
        // `call_compiled_function_fast`'s push/pop pairing (see that
        // function's doc comment). Without this, a sub taking this
        // positional-light path ran "frameless": `enclosing_routine_exists()`
        // wrongly answered `false` inside its body, so e.g. `EVAL 'return 1'`
        // escaped uncaught instead of being caught by a `CATCH` around the
        // `EVAL` (ADR-0037 Slice 1). All three `Symbol`s are pre-resolved
        // rather than interned here: the name is threaded from the call site
        // (`CompiledCode::const_sym`), the package and defining file are
        // cached on the `CompiledFunction`. Interning them per call cost
        // ~26% on `benchmarks/bench-fib.raku`, since this is the hottest
        // dispatch path and `Symbol::intern` hashes the whole string.
        self.push_routine_with_visibility(
            cf.package_sym(),
            func_name_sym,
            self.current_source_line(),
            self.executing_source_file_sym(),
            cf.source_file_sym(),
            cf.is_hidden_from_backtrace,
            Arc::as_ptr(&cf.code) as usize,
            cf.code.outer_is_unit,
        );
        self.bind_lexsub_call_cells(Arc::as_ptr(&cf.code) as usize, func_name_sym, None);
        if value_only_result {
            self.mark_top_frame_value_only_result();
        }
        let routine_frame_index = self.routine_stack_len() - 1;

        // A routine (sub/method) body is its own topicalizer for a bare
        // `when`/`default`: a matching `when` sets the global `when_matched`
        // flag (and returns via the succeed signal, caught by the
        // `return_value.is_some()` arm below). That flag must not leak to the
        // caller — otherwise a routine with a bare `when`, called from inside an
        // enclosing `given`/`with` body, would leave `when_matched` true and the
        // enclosing block would break early, skipping the rest of its statements
        // (e.g. `given $x { $r = f(); say $r }` never runs the `say`). Reset it
        // for the routine body and restore the caller's value on exit.
        let saved_when_matched = self.topic_state.when_matched();
        if cf.code.is_routine {
            self.topic_state.set_when_matched(false);
        }
        // Panic-unwind safety: this fast path bypasses `push_call_frame`, so
        // none of the caller-side state saved above (`self.locals`,
        // `self.env`/`caller_env`, `loop_local_vars`,
        // `loop_local_saved_env`, `active_loop_param_names`,
        // `block_declared_vars`, `when_matched`, pragmas, the current
        // package/source line, and the routine-stack push above) is
        // registered on any rollback list `recover_call_frames_after_panic`
        // (the top-level `catch_unwind` boundary's rollback) knows about. A
        // Rust panic raised inside the body loop below (e.g. an arithmetic
        // overflow indexing an array) would otherwise unwind straight past
        // every restore statement after this loop, permanently leaving the
        // caller running on the panicking callee's own locals/env. Unlike
        // the single-field `ReadonlyFrameGuard` bug
        // this mirrors, there is no single `Box<Cell<_>>` this state can be
        // moved behind for an RAII guard: `self.locals` and friends are
        // plain fields mutated by thousands of call sites throughout the
        // VM, so retrofitting the `vm_call_state_guard.rs` v3 pattern onto
        // each of them would be an unrelated, much larger refactor. Instead,
        // catch a panic raised inside this loop right here, restore every
        // piece of state exactly as the normal completion path below does,
        // then resume the unwind — so an enclosing `catch_unwind` boundary
        // (e.g. a `try{}`) resumes the caller on its own, intact state. This
        // costs nothing on the non-panicking path: `catch_unwind` has no
        // runtime overhead unless a panic actually occurs. See
        // `news/2026-08/light-call-state-leak-on-panic-unwind.md`.
        // Marked once the parameters are bound: the binder resolves each
        // argument's source variable, which is the caller's (ADR-12529).
        if link_to_unit {
            self.link_frame_to_code_unit(&cf.code);
        }
        let light_steps = self.enter_light_steps(cf, func_name_sym);
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        let entry_call_depth = self.call_frames.len();
        // Set when the prologue failed: the call's error is a binding error.
        let mut failed_bind_args: Option<Vec<Value>> = None;
        let body_outcome = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            // ADR-19820 §5: a routine a parkable frame calls may join the chain
            // of parkable frames (`vm_task_park`); a resumed one continues where
            // it parked.
            let task_claim = self.claim_routine_frame(cf, saved_stack_depth, false);
            let task_frame = !matches!(task_claim, super::vm_task_park::TaskRootClaim::No);
            let task_resumed = matches!(task_claim, super::vm_task_park::TaskRootClaim::Resume(_));
            let (mut ip, is_task_root) =
                self.task_frame_start(&cf.code, task_claim, saved_stack_depth);
            let resumed = spec_resume.is_some();
            if resumed {
                ip = super::vm_spec_run::apply_spec_resume(self, &cf.code, spec_resume.take());
            }
            let mut result = Ok(());
            // A resumed frame restored the prologue's values with its locals.
            if run_prologue
                && !task_resumed
                && let Err(e) = self.run_light_prologue(
                    cf,
                    (prologue, param_slots),
                    (actual_count, run_wheres),
                    &mut failed_bind_args,
                )
            {
                result = Err(e);
                ip = cf.code.ops.len();
            }
            let mut explicit_return: Option<Value> = None;
            let mut explicit_origin = crate::value::ReturnOrigin::Routine;
            let mut fail_bypass = false;
            let polls = crate::vm::vm_poll::DispatchPolls::enter(&cf.code);
            let frame_caller_code = self.current_code;
            while ip < cf.code.ops.len() {
                // JIT entry (ADR-0004 J1): at body start, run the whole body
                // natively when the chunk is hot and Tier A-compilable. The
                // native outcome has the same shape as one `exec_one` step
                // (explicit return / fail / error travel as `Err`), so it
                // threads through the same match arms below.
                let step = if ip == 0
                    && !is_task_root
                    && !resumed
                    && let Some(r) =
                        crate::vm::vm_jit::try_enter(self, &cf.code, compiled_fns, polls)
                {
                    ip = cf.code.ops.len();
                    r
                } else {
                    self.exec_one_ladder_polled(
                        &cf.code,
                        &mut ip,
                        compiled_fns,
                        polls,
                        entry_given_depth,
                    )
                };
                match step {
                    Ok(()) => {}
                    // CX::Warn carries its resume value in `return_value`; it is a
                    // control signal for the caller's loop / CONTROL handler, NOT
                    // an explicit return — don't let the next arm swallow it.
                    Err(e) if e.is_warn() => {
                        loan_env!(self, restore_let_saves(let_mark));
                        result = Err(e);
                        break;
                    }
                    Err(e)
                        if e.return_value.is_some()
                            && !e.is_yield_signal()
                            && !cf.code.lets_succeed_through(&e) =>
                    {
                        // Non-local return: if the signal targets a specific
                        // callable, only catch it if this routine is the target
                        // (mirrors `call_compiled_function_named`'s decline
                        // check). This path skips the callable_id env-marker
                        // insert other dispatch paths do (a documented perf
                        // trade-off — see this fn's doc comment), so resolve it
                        // lazily here, only when a signal actually carries a
                        // target: the overwhelmingly common case (an ordinary
                        // untargeted `return`) never pays this lookup. Without
                        // this check, a targeted return (ADR-0037 Slice 4's
                        // `EVAL ..., context => $ctx`, or a bare block's `return`
                        // escaping toward an enclosing routine past this one) was
                        // swallowed here unconditionally instead of propagating
                        // to its actual target.
                        let catch_verdict = e.catch_return_passes_frame(routine_frame_index);
                        if catch_verdict == Some(true) {
                            loan_env!(self, restore_let_saves(let_mark));
                            result = Err(e);
                            break;
                        }
                        if catch_verdict.is_none()
                            && let Some(target_id) = e.return_target_callable_id()
                        {
                            let my_id = self.registration_clone_id(&cf.package, func_name);
                            if my_id != Some(target_id) {
                                loan_env!(self, restore_let_saves(let_mark));
                                result = Err(e);
                                break;
                            }
                        }
                        explicit_origin = e.return_origin();
                        let ret_val = e.return_value.unwrap();
                        explicit_return = Some(ret_val.clone());
                        self.stack.truncate(saved_stack_depth);
                        self.stack.push(ret_val.clone());
                        self.resolve_frame_let_saves(let_mark, &ret_val);
                        result = Ok(());
                        break;
                    }
                    Err(e) if e.is_fail() => {
                        if e.fail_passes_frame(self.registration_clone_id(&cf.package, func_name)) {
                            loan_env!(self, restore_let_saves(let_mark));
                            result = Err(e);
                            break;
                        }
                        fail_bypass = true;
                        let failure = self.fail_error_to_failure_value(&e);
                        loan_env!(self, restore_let_saves(let_mark));
                        self.stack.truncate(saved_stack_depth);
                        self.stack.push(failure);
                        result = Ok(());
                        break;
                    }
                    Err(mut e) => {
                        if is_task_root
                            && self.frame_parks(&mut e, &cf.code, &mut ip, saved_stack_depth)
                        {
                            self.park_routine_frame(cf, ip);
                        }
                        loan_env!(self, restore_let_saves(let_mark));
                        result = Err(e);
                        break;
                    }
                }
                if self.control.is_halted() {
                    break;
                }
            }
            self.current_code = frame_caller_code;
            if task_frame {
                self.async_state.leave_task_frame(&result);
            }
            (result, explicit_return, fail_bypass, explicit_origin)
        }));
        let (result, explicit_return, fail_bypass, explicit_origin) = match body_outcome {
            Ok(triple) => triple,
            Err(panic_payload) => {
                self.unwind_call_frames_to(entry_call_depth);
                // Restore every piece of caller-side state this function
                // manages outside RAII, mirroring the unconditional
                // restoration below (see this loop's doc comment above),
                // before re-raising so `self` is coherent again by the time
                // an enclosing `catch_unwind` boundary resumes the caller.
                self.unwind_inline_given_scopes(entry_given_depth);
                self.pop_routine();
                self.pop_light_call_caller_frame(pushed_caller_frame);
                self.unwind_light_steps(light_steps);
                if cf.code.is_routine {
                    self.topic_state.set_when_matched(saved_when_matched);
                }
                self.restore_pragma_state(saved_pragmas);
                self.stack.truncate(saved_stack_depth.min(self.stack.len()));
                self.cur_source_line = saved_line;
                self.locals.pop_frame(saved_locals_base);
                self.topic_state
                    .loop_local_vars
                    .pop_frame(saved_loop_local_vars);
                self.topic_state
                    .loop_local_saved_env
                    .pop_frame(saved_loop_local_saved_env);
                self.topic_state
                    .active_loop_param_names
                    .pop_frame(saved_active_loop_param_names);
                self.topic_state
                    .active_loop_rw_param_names
                    .pop_frame(saved_active_loop_rw_param_names);
                self.lexicals
                    .block_declared_vars
                    .pop_frame(saved_block_declared_vars);
                self.local_bind_pairs = std::mem::take(&mut saved_local_bind_pairs);
                self.finish_light_env(cf, caller_env);
                self.leave_routine_package(saved_package);
                self.current_unit = saved_unit;
                std::panic::resume_unwind(panic_payload);
            }
        };

        let ret_val = if result.is_ok() {
            if self.stack.len() > saved_stack_depth {
                self.stack.pop().unwrap_or(Value::NIL)
            } else {
                Value::NIL
            }
        } else {
            Value::NIL
        };
        self.unwind_inline_given_scopes(entry_given_depth);

        // Natural fall-through completion (no explicit return / fail / error
        // break arm): resolve the body's own `let`/`temp` saves against the
        // value it produced, so a `sub f { temp $x = ... }` with no explicit
        // return does not leak the temporized value into the caller's scope and
        // a `sub f { let $x = ...; Nil }` restores it (#7646).
        // Before the routine frame is popped: a module's file-scope variable is
        // found through it (`unit_lexical_slot_mut`).
        if result.is_ok() && explicit_return.is_none() && !fail_bypass {
            self.resolve_frame_let_saves(let_mark, &ret_val);
        }

        // Pop the routine frame pushed above -- see its push site for the
        // rationale. Paired unconditionally with the push: every loop exit
        // above (explicit return / fail / error / natural fall-through)
        // reaches this point, there is no early `return` between push and
        // here.
        self.leave_light_steps(cf, light_steps);
        self.pop_routine();
        self.pop_light_call_caller_frame(pushed_caller_frame);

        // Restore the caller's `when_matched` — a bare `when` inside this
        // routine body must not leak its match state to an enclosing given/with.
        if cf.code.is_routine {
            self.topic_state.set_when_matched(saved_when_matched);
        }
        // Restore the caller's pragma state (fatal/strict/newline/monkey-typing).
        self.restore_pragma_state(saved_pragmas);

        self.stack.truncate(saved_stack_depth);

        self.cur_source_line = saved_line;
        let sigilless_topic_finals = if sigilless_bits.topic != 0 {
            self.light_sigilless_topic_finals(cf, sigilless_bits.topic, &sigilless_topic_bound)
        } else {
            Vec::new()
        };
        let owed_returned = self.locals.owed().result_owed();
        self.locals.pop_frame(saved_locals_base);
        self.topic_state
            .loop_local_vars
            .pop_frame(saved_loop_local_vars);
        self.topic_state
            .loop_local_saved_env
            .pop_frame(saved_loop_local_saved_env);
        self.topic_state
            .active_loop_param_names
            .pop_frame(saved_active_loop_param_names);
        self.topic_state
            .active_loop_rw_param_names
            .pop_frame(saved_active_loop_rw_param_names);
        self.lexicals
            .block_declared_vars
            .pop_frame(saved_block_declared_vars);
        self.local_bind_pairs = std::mem::take(&mut saved_local_bind_pairs);
        // (Readonly scope closed by `_readonly_guard`'s `Drop`.)

        // Restore the caller env, dropping the callee's own bindings (nothing
        // is copied back, ADR-12529 §3 slice 41). Shared with the
        // panic-recovery arm above via `finish_light_env` so a Rust panic
        // mid-body cannot leave the caller's env pointed at the callee's own
        // overlay.
        let cached_return = self.light_cached_return_spec(cf, result.is_ok());
        self.finish_light_env(cf, caller_env);
        if !sigilless_topic_finals.is_empty() {
            self.write_back_light_sigilless_topics(
                sigilless_topic_finals,
                sigilless_bits.topic_slot,
            );
        }
        self.leave_routine_package(saved_package);
        // Leave the callee's compilation unit HERE, alongside every other
        // piece of per-call state, and not after the return-type check below:
        // that check has its own `return Err(...)`, and with the restore after
        // it the caller resumed with `current_unit` still naming the callee's
        // unit. `current_unit` is what user-declared operator scoping resolves
        // against (`user_infix_override` -> `declaring_unit_is_in_scope`), so a
        // caught return-type failure would silently re-scope the caller's
        // operators. Found while working #7558, whose closed branch made
        // cross-unit light calls reachable; on `main` the leak is latent,
        // because a call into another compilation unit does not take this path
        // today (verified under `rust-gdb`: neither `bad-return(1)`,
        // `Mod::bad-return(1)` nor `&bad-return(1)` for a `use`d module reaches
        // this function). Nothing between here and the old restore point reads
        // `current_unit`, so moving it up is behaviour-preserving today and
        // correct once such a call does arrive.
        self.current_unit = saved_unit;

        let finished = match &cached_return {
            Some(spec) => self.light_finish_cached_return(
                cf,
                spec,
                fail_bypass,
                (&explicit_return, explicit_origin),
                &ret_val,
            ),
            None => self.light_finish_return(
                cf,
                result.is_ok(),
                &explicit_return,
                &ret_val,
                fail_bypass,
                explicit_origin,
            ),
        };
        let definite_value = self.with_returning_frame(finished, || {
            ReturningRoutine::of_function(cf, func_name_sym)
        })?;

        // ADR-20111: the body returned a parameter bare under an owed site;
        // its result lands at `args_base` of the caller's operand stack, where
        // the enclosing call pays the Scalar or binds the value. A definite
        // return replaces the value, so it owes nothing.
        if owed_returned && result.is_ok() && !fail_bypass && definite_value.is_none() {
            return Ok(self.owe_call_result(explicit_return.unwrap_or(ret_val), args_base));
        }
        match result {
            Ok(()) if fail_bypass => Ok(ret_val),
            Ok(()) => {
                if let Some(v) = definite_value {
                    Ok(v)
                } else if let Some(v) = explicit_return {
                    Ok(v)
                } else {
                    Ok(ret_val)
                }
            }
            Err(e) => Err(match failed_bind_args {
                Some(args) => self.light_prologue_error(e, site, cf, func_name, args),
                None => e,
            }),
        }
    }

    /// What a light call does with its body's outcome before returning: a
    /// definite constant return spec (`--> Nil`, `--> True`) answers its
    /// constant (`Some`), and a declared fast return type is checked against
    /// the value (`X::TypeCheck::Return` on a mismatch). A body that completes
    /// on a `Proxy` answers its FETCHed value (`Some`) once the check passes.
    /// Shared by the positional-light and named-light paths so they cannot
    /// drift.
    // Cost: O(1) for a fast return type or a constant spec, plus a returned
    // Proxy's FETCH.
    pub(super) fn light_finish_return(
        &mut self,
        cf: &CompiledFunction,
        result_ok: bool,
        explicit_return: &Option<Value>,
        ret_val: &Value,
        fail_bypass: bool,
        explicit_origin: crate::value::ReturnOrigin,
    ) -> Result<Option<Value>, RuntimeError> {
        // A definite constant return spec (`--> Nil`, `--> True`, `--> 42`,
        // #9074) is not a type check: mirror `finalize_return_with_spec`'s
        // definite arm. A `fail` bypasses it; a bare `return` and a natural
        // completion yield the constant (the latter after sinking the body's
        // value, so a trailing lazy `.map` still runs); a `.return` with a
        // non-Nil value is `X::AdHoc`.
        let definite_value = if let Some(konst) = &cf.return_definite_const
            && result_ok
            && !fail_bypass
        {
            match explicit_return {
                // Only `27.return` checks the pinned value; a `return 27`
                // from a nested block returns its own argument (rakudo's
                // `return` sub never checks), see `finalize_return_with_spec`.
                Some(v) if !v.is_nil() && explicit_origin == crate::value::ReturnOrigin::Method => {
                    let spec = cf.return_type.as_deref().unwrap_or("Nil");
                    return Err(self.malformed_return_value_error(v, spec));
                }
                // A nested `return` hands back its own `Nil` too (#20539).
                Some(v) if !v.is_nil() || explicit_origin == crate::value::ReturnOrigin::Nested => {
                    None
                }
                Some(_) => Some(konst.clone()),
                None => {
                    self.sink_for_definite_return(ret_val)?;
                    Some(konst.clone())
                }
            }
        } else {
            None
        };

        // Return type check (if specified). Allows type objects, Nil, and Failure through.
        if result_ok
            && cf.return_definite_const.is_none()
            && let Some(ref rt) = cf.return_type
        {
            let check_val = explicit_return.as_ref().unwrap_or(ret_val);
            // A routine that returns no container checks a returned `Proxy`
            // by its FETCH, as the full call path does
            // (`fetch_checked_proxy_return`, #20782, #22236). A natural
            // completion hands the fetched value back, so the caller does not
            // FETCH again; an explicit `return` keeps the Proxy, and rakudo
            // FETCHes it once more at the call site too.
            if check_val.is_proxy_value() && !cf.returns_container() && !fail_bypass {
                let fetched = self.auto_fetch_proxy(check_val)?;
                self.light_check_return_type(rt, cf.return_fast_type, cf.return_smiley, &fetched)?;
                return Ok(if explicit_return.is_none() {
                    Some(fetched)
                } else {
                    definite_value
                });
            }
            self.light_check_return_type(rt, cf.return_fast_type, cf.return_smiley, check_val)?;
            if !fail_bypass
                && !cf.returns_container()
                && let Some(unboxed) = self.native_return(rt, check_val)
            {
                return unboxed.map(Some);
            }
        }
        Ok(definite_value)
    }

    /// Whether `val` satisfies `cf`'s declared return type by its tag alone: a
    /// built-in type without a smiley, classified at registration, and a value
    /// that is no container the general check would look into. `false` decides
    /// nothing.
    // Cost: O(1).
    #[inline]
    pub(super) fn core_return_type_admits(&mut self, cf: &CompiledFunction, val: &Value) -> bool {
        matches!(
            cf.return_fast_type,
            Some(crate::opcode::FastParamCheck::Fast { kind, name_sym, .. })
                if cf.return_smiley.is_none()
                    && cf.return_definite_const.is_none()
                    && !val.is_container_ref()
                    && !val.is_proxy_value()
                    && self.light_return_check(val, kind, name_sym)
                    && (!kind.is_native() || is_unboxed_value(val))
        )
    }

    /// Check `check_val` against a declared light return type `rt`, with the
    /// plan [`crate::opcode::CompiledFunction::return_fast_plan`] made for it:
    /// the tag check for a built-in base and its smiley, the general matcher
    /// for any shape the tag check cannot classify. The light call paths and
    /// a TRIR routine's return share it, so they raise the same
    /// `X::TypeCheck::Return` for the same value.
    // Cost: O(1) for a fast return type; one `type_matches_value` otherwise.
    pub(crate) fn light_check_return_type(
        &mut self,
        rt: &str,
        return_fast_type: Option<crate::opcode::FastParamCheck>,
        return_smiley: Option<crate::opcode::TypeSmiley>,
        check_val: &Value,
    ) -> Result<(), RuntimeError> {
        // A returned container (a parameter's read-only Scalar, #17094) is
        // checked by the value it holds.
        if check_val.is_container_ref() {
            let held = check_val.deref_container();
            return self.light_check_return_type(rt, return_fast_type, return_smiley, &held);
        }
        let passed = match return_fast_type {
            // `--> Bool:D`: the smiley first, then the base by tag. A
            // shape the smiley check cannot classify takes the general
            // matcher with the whole spelling, and so does a value the
            // tag check rejects (a type object of a subclass for `:U`),
            // so a rejection is always the general path's verdict.
            Some(crate::opcode::FastParamCheck::Fast { kind, name_sym, .. })
                if return_smiley.is_some() =>
            {
                let smiley = return_smiley.expect("guarded above");
                match light_return_smiley_check(check_val, smiley) {
                    Some(true) => {
                        self.light_return_check(check_val, kind, name_sym)
                            || self.type_matches_value(rt, check_val)
                    }
                    Some(false) => false,
                    None => self.type_matches_value(rt, check_val),
                }
            }
            Some(crate::opcode::FastParamCheck::Fast { kind, name_sym, .. }) => {
                self.light_return_check(check_val, kind, name_sym)
            }
            _ if crate::opcode::TypeSmiley::split(rt).1.is_some() => {
                self.type_matches_value(rt, check_val)
            }
            _ if rt == "UInt" => self.light_return_check(
                check_val,
                crate::opcode::FastParamType::UInt,
                crate::symbol::Symbol::intern(rt),
            ),
            _ => light_return_type_check(check_val, rt),
        };
        // An object of a class that is an `Int`, or that has a box target,
        // unboxes too.
        let passed = passed
            || (matches!(check_val.view(), ValueView::Instance { .. })
                && crate::native_types::is_native_array_element_type(rt)
                && (self.type_matches_value(rt, check_val)
                    || self.box_target_returned(rt, check_val).is_some()));
        if !passed {
            // The SAME typed `X::TypeCheck::Return` the general return-value
            // path raises. A bare `RuntimeError` here was invisible to
            // `throws-like ..., X::TypeCheck::Return` (#7573).
            return Err(self.throw_type_check_return(rt, check_val));
        }
        Ok(())
    }

    /// Does `val` satisfy a parameter's `Any` constraint
    /// ([`crate::opcode::FastParamCheck::RequiresAny`])? Only a type object or
    /// an object of a user class can be `Mu`-only; every other value shape is
    /// `Any` without a lookup.
    // Cost: O(1) for a builtin value; O(m) for a type object or an instance,
    // m = its class's MRO (`type_matches_value`).
    #[inline]
    pub(crate) fn light_arg_is_any(&mut self, val: &Value) -> bool {
        !light_arg_any_needs_lookup(val) || self.type_matches_value("Any", val)
    }
}

/// [`is_fast_type_name`] for a declared return type, which may also
/// carry a `:D` / `:U` smiley (`--> Bool:D`): the light return check
/// answers the smiley itself ([`light_return_smiley_check`]) and the
/// base by tag.
// Cost: O(1).
pub(crate) fn is_fast_return_type_name(name: &str) -> bool {
    crate::opcode::fast_param_check::is_fast_return_type_name(name)
}

/// The definiteness half of a smiley return type (`--> Int:D`) on the
/// light paths: `Some(verdict)` when the value's shape answers it, `None`
/// for a shape only the general matcher can classify (a mixin, a
/// junction, a container of another kind), which the caller then hands to
/// `type_matches_value` with the whole spelling. `Nil` and a `Failure`
/// pass any return type, as in the general return check.
// Cost: O(1).
fn light_return_smiley_check(val: &Value, smiley: crate::opcode::TypeSmiley) -> Option<bool> {
    use crate::opcode::TypeSmiley as S;
    if val.is_nil() {
        return Some(true);
    }
    match val.view() {
        ValueView::Package(_) => Some(smiley == S::Undefined),
        ValueView::Instance { class_name, .. } => {
            Some(crate::value::failure_class::is_failure_class(class_name) || smiley == S::Definite)
        }
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Str(_)
        | ValueView::Num(_)
        | ValueView::Bool(_)
        | ValueView::Rat(_, _) => Some(smiley == S::Definite),
        _ => None,
    }
}

/// [`crate::opcode::fast_param_check::light_param_smiley_admits`].
// Cost: O(1).
#[inline]
pub(crate) fn light_param_smiley_admits(val: &Value, smiley: crate::opcode::TypeSmiley) -> bool {
    crate::opcode::fast_param_check::light_param_smiley_admits(val, smiley)
}

/// Check if a type name is one of the basic types that fast_type_check
/// handles: a light-checkable name, or a boxed concrete one with a
/// `:D`/`:U` smiley (see `crate::opcode::FastParamCheck::of_param`).
// Cost: O(1).
pub(super) fn is_fast_type_name(name: &str) -> bool {
    crate::opcode::fast_param_check::is_fast_type_name(name)
}

/// [`crate::opcode::fast_param_check::fast_type_check_tagged`].
// Cost: O(1), or an MRO walk for a mixin.
#[inline]
pub(crate) fn fast_type_check_tagged(
    val: &Value,
    kind: crate::opcode::FastParamType,
    name_sym: Symbol,
) -> bool {
    crate::opcode::fast_param_check::fast_type_check_tagged(val, kind, name_sym)
}

/// Whether [`crate::runtime::Interpreter::light_arg_is_any`] has to ask the type checker about
/// `val`; every other value is an `Any` without a lookup.
// Cost: O(1).
#[inline]
pub(crate) fn light_arg_any_needs_lookup(val: &Value) -> bool {
    // A lazy Match (a grammar action's `$/`) is an `Any`, as the type
    // checker's own lazy-Match fast path answers; viewing it here would
    // materialize its attribute map for nothing.
    if val.is_lazy_match_value() {
        return false;
    }
    // A package, an instance or a mixin needs the lookup; a raw
    // native-element `VMArray` is not an `Any` (#12689). All from the tag
    // (ADR-22594).
    val.is_package_value()
        || val.is_instance_view_value()
        || val.is_mixin_value()
        || val.is_vm_array()
}

/// Whether `val` is a plain integer, number or string, which a native return
/// type hands back as it is.
// Cost: O(1).
#[inline]
pub(super) fn is_unboxed_value(val: &Value) -> bool {
    matches!(
        val.view(),
        ValueView::Int(_) | ValueView::Num(_) | ValueView::Str(_)
    )
}

/// Whether `val` is a value a routine of the native return type `kind` may
/// answer: one of the boxed type the native one unboxes, and no type object
/// (#24992). `None` when `kind` is no native type.
// Cost: O(1), or one `isa` walk for an allomorph or a mixin.
#[inline]
pub(crate) fn native_return_admits(
    val: &Value,
    kind: crate::opcode::FastParamType,
) -> Option<bool> {
    use crate::opcode::FastParamType as T;
    let boxed = match kind {
        T::NativeInt | T::NativeIntSized => "Int",
        T::NativeStr => "Str",
        T::NativeNum => "Num",
        _ => return None,
    };
    Some(match val.view() {
        ValueView::Package(_) => false,
        ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_) => boxed == "Int",
        ValueView::Str(_) => boxed == "Str",
        ValueView::Num(_) => boxed == "Num",
        ValueView::Instance { class_name, .. }
            if crate::value::failure_class::is_failure_class(class_name) =>
        {
            true
        }
        _ => val.isa_check(boxed),
    })
}

/// Return type check that handles type objects, Nil, and Failure passthrough.
fn light_return_type_check(val: &Value, type_name: &str) -> bool {
    // Nil and Failure always pass return type checks
    if val.is_nil() {
        return true;
    }
    if let Some(admitted) =
        crate::opcode::FastParamType::of(type_name).and_then(|kind| native_return_admits(val, kind))
    {
        return admitted;
    }
    if let ValueView::Instance { class_name, .. } = val.view()
        && crate::value::failure_class::is_failure_class(class_name)
    {
        return true;
    }
    // Type objects (Package values) that match the return type pass
    if let ValueView::Package(sym) = val.view() {
        let sym = sym.resolve();
        return sym == type_name || type_name == "Mu" || (type_name == "Any" && sym != "Mu");
    }
    fast_type_check(val, type_name)
}

/// [`light_return_type_check`] against a return type already
/// classified at registration time (`CompiledFunction::return_fast_type`).
///
/// One `view()` dispatch answers what the by-name form asks in four
/// (`is_nil`, the `Failure` probe, the type-object probe, then
/// `fast_type_check`'s own two). The arms mirror it exactly -- note the
/// deliberate asymmetry with the *parameter* check: a returned type object
/// must match the declared return type by name even for `Any`/`Mu`/`Cool`.
#[inline]
pub(super) fn light_return_type_check_tagged(
    val: &Value,
    kind: crate::opcode::FastParamType,
    name_sym: Symbol,
) -> bool {
    use crate::opcode::FastParamType as T;
    if val.is_nil() {
        return true;
    }
    // An itemized value is checked as what it holds, as the parameter
    // check (`fast_type_check_tagged`) and the by-name return check do: a
    // Bool read out of a real Hash element is itemized
    // (`itemize_for_hash_element`), so `sub f(%h --> Bool) { %h<k> }` was
    // refused with "expected Bool but got Bool (False)" (EEL's
    // `nullable`).
    let val = val.descalarize();
    if let Some(admitted) = native_return_admits(val, kind) {
        return admitted;
    }
    match val.view() {
        // A `Failure` passes any return type; any other instance satisfies
        // only `Any`/`Mu`, exactly as `fast_type_check`'s `_` arm
        // does (`value_type_name` can never equal one of the five concrete
        // type names for an instance).
        ValueView::Instance { class_name, .. } => {
            crate::value::failure_class::is_failure_class(class_name) || kind == T::Wild
        }
        // A returned type object satisfies the return type it is named
        // after; `Mu` takes every one (`sub f(Mu $n --> Mu) {
        // $n.parent }` returning a `Bt` type object, Selkie's
        // `next-ancestor`) and `Any` every one but `Mu` itself.
        ValueView::Package(sym) => {
            sym == name_sym
                // The `Bool` type object is an `Int` type object too, as
                // in the parameter check (`fast_type_check_tagged`).
                || (kind == T::Int && sym.with_str(|n| n == "Bool"))
                || match kind {
                    T::Wild => name_sym.with_str(|n| n == "Mu") || sym.with_str(|s| s != "Mu"),
                    _ => false,
                }
        }
        ValueView::Mixin(..) => name_sym.with_str(|n| val.isa_check(n)),
        ValueView::Int(_) | ValueView::BigInt(_) => matches!(kind, T::Int | T::Wild),
        ValueView::Str(_) => matches!(kind, T::Str | T::Wild),
        ValueView::Num(_) => matches!(kind, T::Num | T::Wild),
        // `Bool` is-an `Int`: it satisfies an `Int` return type too.
        ValueView::Bool(_) => matches!(kind, T::Bool | T::Int | T::Wild),
        ValueView::Rat(_, _) => matches!(kind, T::Rat | T::Wild),
        _ => kind == T::Wild,
    }
}

/// Fast type check for common types.
pub(super) fn fast_type_check(val: &Value, type_name: &str) -> bool {
    // A `:D`/`:U` constraint (`is_fast_type_name` admits one on a boxed
    // concrete base): the base, then the smiley.
    if let (base, Some(smiley)) = crate::opcode::TypeSmiley::split(type_name) {
        return fast_type_check(val, base) && light_param_smiley_admits(val, smiley);
    }
    // An itemized value is checked as what it holds; see the tagged form.
    let val = val.descalarize();
    // Allomorphs (`IntStr`/`NumStr`/`RatStr`/...) and other mixed-in values
    // are `Mixin`s: an `IntStr` must satisfy `Int` (via its inner value) and
    // `Str` (via its mixin), just like `~~` does. Delegate to the full
    // `isa_check`, which already handles every allomorph/mixin case, rather
    // than matching only the plain scalar variant below. `isa_check` only
    // ever matches a BOXED type name (`Value::isa_or_does_check`'s MRO
    // entries are always `"Int"`/`"Str"`/`"Num"`, never lowercase), so a
    // native constraint must probe the boxed spelling instead of its own
    // -- an allomorph "is" a native type in exactly the cases it "is" the
    // boxed one (raku: `sub f(str $x){}; f(<42>)` binds the `IntStr`'s
    // string half).
    if matches!(val.view(), ValueView::Mixin(..)) {
        let boxed_name = match type_name {
            "int" => "Int",
            n if crate::runtime::native_types::is_native_int_type(n) => "Int",
            "str" => "Str",
            "num" => "Num",
            other => other,
        };
        return val.isa_check(boxed_name);
    }
    // A type object (an undefined value of the given type, e.g. the bare
    // term `Int`) satisfies a smiley-less nominal type constraint: `Int
    // $a` means `Int:_`, which accepts both `Int:D` and `Int:U`. Every
    // `type_name` that reaches this function is guaranteed smiley-free —
    // `is_fast_type_name` (the sole gate onto the light/positional-light
    // fast call paths, `vm_call_eligibility.rs`) rejects a smiley-bearing
    // constraint string like `"Int:D"` outright (it never equals a bare
    // `"Int"`/`"Str"`/... name), so an explicit `:D`/`:U`/`:_` signature
    // never reaches `fast_type_check` at all and keeps going through the
    // full `bind_function_args_values` path, which enforces the smiley
    // correctly. Only the true bare form reaches here, and it must accept
    // the matching type object (`is { sub a(Int $a) { $a }; a Int }(),
    // Int`, roast/S06-parameters/smiley.t). `Any`/`Mu` are handled
    // by their own `=> true` arm below (they accept every value,
    // defined or not, including a type object of any name) rather than
    // this by-name match — a bare-word `Str` passed to an `Any $a` param
    // must not be rejected just because `"Str" != "Any"`. `Cool` is NOT
    // one of them: a user class instance does not do `Cool`, so it is not
    // a fast type name at all and never reaches here (#7573).
    if let ValueView::Package(sym) = val.view()
        && !matches!(type_name, "Any" | "Mu")
    {
        return sym.as_str() == type_name || (type_name == "Int" && sym.with_str(|n| n == "Bool"));
    }
    // An enum value satisfies the base type its values carry (`our Str enum
    // S «:A<a>»` — `S::A` is a `Str`), which neither the by-name arms below
    // nor `value_type_name` (which answers the enum's own name) can see.
    if let ValueView::Enum { value: ev, .. } = val.view() {
        return match (type_name, ev) {
            ("Str" | "str", crate::value::EnumValue::Str(_))
            | ("Int" | "int", crate::value::EnumValue::Int(_))
            | ("Any" | "Mu", _) => true,
            (n, crate::value::EnumValue::Int(_))
                if crate::runtime::native_types::is_native_int_type(n) =>
            {
                true
            }
            _ => runtime::value_type_name(val) == type_name,
        };
    }
    match type_name {
        // `Bool` is-an `Int` (`Bool.^mro` is `Bool, Int, Cool, ...`), so it
        // binds an `Int` parameter exactly as the general binder lets it.
        "Int" => matches!(
            val.view(),
            ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_)
        ),
        "Str" => matches!(val.view(), ValueView::Str(_)),
        "Num" => matches!(val.view(), ValueView::Num(_)),
        "Bool" => matches!(val.view(), ValueView::Bool(_)),
        "Rat" => matches!(val.view(), ValueView::Rat(_, _)),
        // Native `int` also accepts `Bool` (unboxed at the bind site --
        // see the coercion step in the light-call bind loops, #8686
        // Phase 0); native `str`/`num` need no such coercion, so they
        // match exactly like their boxed counterparts above.
        // Sized spellings (`uint32`, ...) admit the same shapes (#9506).
        n if n == "int" || crate::runtime::native_types::is_native_int_type(n) => matches!(
            val.view(),
            ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_)
        ),
        "str" => matches!(val.view(), ValueView::Str(_)),
        "num" => matches!(val.view(), ValueView::Num(_)),
        "Any" | "Mu" => true,
        _ => {
            let actual = runtime::value_type_name(val);
            actual == type_name
        }
    }
}
