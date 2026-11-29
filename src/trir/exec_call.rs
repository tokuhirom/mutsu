//! The two call ops of a TRIR body — ADR-0110 §3.3.
//!
//! `CallTr` is the static linkage the ADR describes: the callee was resolved
//! at compile time, its signature is known at the call site, so the binder is
//! compiled away and a native `is rw` parameter is passed as a reference to
//! the caller's own slot rather than as a container.
//!
//! `CallGen` is the escape the ADR's Stage 2 list does not name but
//! `JSON::Fast` needs on every one of its scanner routines: the hot loop is
//! typed and the routine ends in a `die` helper that is arbitrary Raku.
//! Refusing the routine for the cold path would leave the hot loop untyped,
//! so instead the call goes out through the ordinary dispatch — boxed
//! arguments, boxed result. Nothing about it is a fallback *inside* the
//! instruction set: a call is a call, TRIR simply did not resolve this one.

use super::exec::TrOutcome;
use super::frame::TrFrame;
use super::{TrArg, TrCallee, TrChunk, TrKind};
use crate::opcode::CompiledFns;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {
    /// `use fatal`: explode an unhandled Failure among a call site's object
    /// arguments before the callee runs, as every interpreter call arm does
    /// (`explode_if_fatal_failure_in_call_args`). The arguments are read in
    /// place -- a by-variable one from the frame's slot, an evaluated one from
    /// the top of the object stack -- so nothing is popped. Native arguments
    /// are machine integers and can never be a Failure.
    ///
    /// Gated on `chunk_captured_fatal_mode` -- the CALLING chunk's own
    /// `captured_fatal_mode` (#9521), baked at compile time from whether
    /// `use fatal` was lexically active where the chunk was declared -- not
    /// `Interpreter::fatal_mode`/`lexical_fatal_mode`, neither of which a TRIR
    /// chunk's own execution maintains (see `lexical_fatal_mode`'s doc
    /// comment). `require`/`defined` are exempt for the same reason
    /// `explode_if_fatal_failure_in_arg_values` exempts them.
    fn trir_explode_fatal_args(
        &self,
        call: &super::TrInnerCall,
        frame: TrFrame,
        chunk_captured_fatal_mode: bool,
    ) -> Result<(), RuntimeError> {
        if !chunk_captured_fatal_mode
            || matches!(call.name.resolve().as_str(), "require" | "defined")
        {
            return Ok(());
        }
        let n_obj = call
            .args
            .iter()
            .filter(|a| matches!(a, TrArg::Value(TrKind::Obj)))
            .count();
        let os_base = self.trir.os.len().saturating_sub(n_obj);
        let obase = frame.obase as usize;
        let mut args: Vec<Value> = self.trir.os[os_base..].to_vec();
        for arg in &call.args {
            if let TrArg::Obj(s) = arg {
                args.push(self.trir.ol[obase + *s as usize].clone());
            }
        }
        self.explode_if_fatal_failure_in_composite_unconditional(&args)
    }

    /// Execute a `CallTr` site. `Ok(None)` means the callee could not be
    /// served after all (it has been replaced, or wrapped), which bails the
    /// whole chunk.
    /// Adopt a call site's recorded source line as the current line
    /// (`TrInnerCall::line`); a site with none leaves it as it is.
    // Cost: O(1).
    #[inline(always)]
    fn trir_adopt_call_line(&mut self, line: u32) {
        if line != 0 {
            self.cur_source_line = i64::from(line);
        }
    }

    pub(super) fn exec_trir_inner_call(
        &mut self,
        chunk: &TrChunk,
        site: u32,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> Result<Option<()>, RuntimeError> {
        let call = &chunk.calls[site as usize];
        let TrCallee::Trir(link) = &call.callee else {
            return Ok(None);
        };
        self.trir_adopt_call_line(call.line);
        self.trir_explode_fatal_args(call, frame, chunk.captured_fatal_mode)?;
        // ADR-0110 §3.3's run-time guard, as on the outermost door.
        if self.any_routine_wrapped() && self.routine_is_wrapped(&call.name.resolve()) {
            return Ok(None);
        }
        if !link.current_in(compiled_fns) {
            return Ok(None);
        }
        let callee = link.chunk.clone();
        let callee_pkg = link.pkg;
        if callee.params.len() != call.args.len() {
            return Ok(None);
        }
        // ADR-0100: refuse while there is still stack to raise with, so deep
        // TRIR recursion becomes a catchable exception rather than a
        // guard-page abort.
        crate::guard_native_stack!(
            self,
            self.exec_trir_inner_call(chunk, site, frame, compiled_fns)
        );

        // The VALUE arguments were pushed left to right, so they are the top
        // `n_nat` entries of the native bank and the top `n_obj` of the boxed
        // one, in argument order. They are read in place and dropped once the
        // callee frame holds them, rather than popped into two vectors
        // allocated per call.
        let mut n_nat = 0usize;
        let mut n_obj = 0usize;
        for arg in &call.args {
            match arg {
                TrArg::Value(TrKind::Int | TrKind::Num) => n_nat += 1,
                TrArg::Value(TrKind::Obj) => n_obj += 1,
                TrArg::Native(..) | TrArg::Obj(_) | TrArg::Ref(..) | TrArg::Outer(_) => {}
            }
        }
        let ns_base = self.trir.ns.len().saturating_sub(n_nat);
        let os_base = self.trir.os.len().saturating_sub(n_obj);
        let mut next_nat = ns_base;
        let mut next_obj = os_base;

        let mut callee_frame = self.trir.push_frame(callee.n_native, callee.n_obj);
        let nbase = frame.nbase as usize;
        let obase = frame.obase as usize;
        let cnb = callee_frame.nbase as usize;
        let cob = callee_frame.obase as usize;
        for (i, p) in callee.params.iter().enumerate() {
            let slot = p.slot as usize;
            match (&call.args[i], p.is_rw) {
                // A native `is rw` parameter: hand it the ABSOLUTE index of
                // the caller's slot. The callee's `GetRefI`/`SetRefI` then
                // write the caller's variable directly, and passing the
                // parameter on keeps naming the same slot.
                (TrArg::Native(s, _), true) => {
                    self.trir.nl[cnb + slot] = (nbase + *s as usize) as i64;
                }
                (TrArg::Ref(s, _), true) => {
                    self.trir.nl[cnb + slot] = self.trir.nl[nbase + *s as usize];
                }
                (TrArg::Native(s, _), false) => {
                    self.trir.nl[cnb + slot] = self.trir.nl[nbase + *s as usize];
                }
                (TrArg::Ref(s, _), false) => {
                    let r = self.trir.nl[nbase + *s as usize] as usize;
                    self.trir.nl[cnb + slot] = self.trir.nl[r];
                }
                (TrArg::Obj(s), _) => {
                    self.trir.ol[cob + slot] = self.trir.ol[obase + *s as usize].clone();
                }
                // Only a generic site passes a free variable by variable
                // (`compile_call_arg`); a resolved one evaluates it to a value.
                (TrArg::Outer(o), _) => {
                    let abs = frame.outer_base as usize + *o as usize;
                    self.trir.ensure_outer(abs);
                    self.trir.ol[cob + slot] = self.trir.outer(abs).clone();
                }
                (TrArg::Value(TrKind::Int | TrKind::Num), _) => {
                    self.trir.nl[cnb + slot] = self.trir.ns.get(next_nat).copied().unwrap_or(0);
                    next_nat += 1;
                }
                (TrArg::Value(TrKind::Obj), _) => {
                    if let Some(v) = self.trir.os.get_mut(next_obj) {
                        self.trir.ol[cob + slot] = std::mem::replace(v, Value::NIL);
                    }
                    next_obj += 1;
                }
            }
        }
        // The consumed values sit below the callee frame's operand marks.
        self.trir.ns.truncate(ns_base);
        self.trir.os.truncate(os_base);
        callee_frame.ns_mark = ns_base as u32;
        callee_frame.os_mark = os_base as u32;
        // The callee's own package, for its body only — see
        // `trir_body_package`. A resolved call may cross packages, and the
        // callee's free variables and `CallGen` sites resolve by name.
        let guard = callee_pkg.map(|p| self.enter_package_guarded_sym(p));
        if !self.trir_seed_outers(&callee, callee_frame) {
            drop(guard);
            self.trir.pop_frame(callee_frame);
            return Ok(None);
        }
        let outcome = self.run_trir_inner_routine(&callee, callee_frame, compiled_fns);
        drop(guard);
        self.trir.pop_frame(callee_frame);
        match outcome? {
            TrOutcome::Value(v) => {
                self.push_trir_result(v, call.result);
                Ok(Some(()))
            }
            TrOutcome::Bail => Ok(None),
        }
    }

    /// Execute a `CallGen` site: box the arguments, dispatch by name through
    /// the ordinary machinery, and take the result back boxed — unless the
    /// site has been linked to the TRIR routine it reaches (`gen_link.rs`).
    /// `Ok(None)` means a linked callee bailed, which bails this chunk too.
    pub(super) fn exec_trir_generic_call(
        &mut self,
        chunk: &TrChunk,
        site: u32,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> Result<Option<()>, RuntimeError> {
        let call = &chunk.calls[site as usize];
        self.trir_adopt_call_line(call.line);
        self.trir_explode_fatal_args(call, frame, chunk.captured_fatal_mode)?;
        let linked = match self.try_trir_forward_link(call, frame, compiled_fns)? {
            super::gen_link::GenOutcome::NotLinked => {
                self.try_trir_gen_link(chunk, site, call, frame, compiled_fns)?
            }
            done => done,
        };
        match linked {
            super::gen_link::GenOutcome::Done => return Ok(Some(())),
            super::gen_link::GenOutcome::Bail => return Ok(None),
            super::gen_link::GenOutcome::NotLinked => {}
        }
        // The generic dispatch is a call out of TRIR: the callee can read the
        // routine stack (ADR-8673 D1). Only the link above is served without
        // pushing the deferred entries.
        self.trir_observe();
        let nbase = frame.nbase as usize;
        let obase = frame.obase as usize;
        // Only a by-variable argument can be handed over as a container, so a
        // call whose arguments are all already-evaluated values needs no
        // signature lookup at all — which is most of them (`die "..."`).
        let rw_mask = if call.args.iter().any(|a| !matches!(a, TrArg::Value(_))) {
            self.trir_callee_rw_mask(&call.name.resolve())
        } else {
            0
        };
        let mut args: Vec<Value> = vec![Value::NIL; call.args.len()];
        for (i, arg) in call.args.iter().enumerate().rev() {
            let wants_container = rw_mask >> i.min(63) & 1 == 1;
            args[i] = match arg {
                TrArg::Value(TrKind::Int) => Value::int(self.ipop()),
                TrArg::Value(TrKind::Num) => Value::num(f64::from_bits(self.ipop() as u64)),
                TrArg::Value(TrKind::Obj) => self.opop(),
                // A named variable. It is handed over as a BARE container
                // only where `rw_mask` says the callee declares that
                // parameter `is rw` — the shape the `is rw` alias pre-pass
                // calls "already a shared cell relayed from an outer `is rw`
                // parameter" and passes through unchanged — and as its plain
                // value everywhere else.
                //
                // Containerizing unconditionally is what a call site does not
                // know enough to do: it is NOT transparent. A container
                // argument reaches a `proto`'s `{*}` re-dispatch as itself
                // and fails the winning candidate's type check against its
                // own type, and `nativecast`'s "type object as its first
                // argument" check rejects it too. An untyped call site emits
                // `WrapVarRef`, whose value is the container only when the
                // variable is genuinely captured; the mask is how a TRIR
                // frame — which has no caller local for `capture_var_cell` to
                // alias — reaches the same place.
                // A readonly parameter of this routine is a value, never a
                // container, so an `is rw` parameter refuses it (#13782).
                TrArg::Native(s, kind) => {
                    let v = kind.box_native(self.trir.nl[nbase + *s as usize]);
                    if wants_container && !chunk.is_readonly_param_slot(*s, *kind) {
                        v.into_container_ref()
                    } else {
                        v
                    }
                }
                TrArg::Ref(s, kind) => {
                    let r = self.trir.nl[nbase + *s as usize] as usize;
                    let v = kind.box_native(self.trir.nl[r]);
                    if wants_container {
                        v.into_container_ref()
                    } else {
                        v
                    }
                }
                TrArg::Obj(s) => {
                    let v = self.trir.ol[obase + *s as usize].clone();
                    if wants_container && !chunk.is_readonly_param_slot(*s, TrKind::Obj) {
                        v.into_container_ref()
                    } else {
                        v
                    }
                }
                // A free variable: the callee's `is rw` parameter binds the
                // cell its store owns, so the write lands where every read of
                // the name looks; the reseed after this call picks it up.
                TrArg::Outer(o) => {
                    let outer = &chunk.outers[*o as usize];
                    if wants_container
                        && let Some(cell) = self.trir_outer_rw_cell(chunk, outer.name)
                    {
                        cell
                    } else {
                        let abs = frame.outer_base as usize + *o as usize;
                        self.trir.ensure_outer(abs);
                        self.trir.outer(abs).clone()
                    }
                }
            };
        }
        let name = call.name.resolve();
        // Mirror `exec_call_func_op`'s save/restore of the multi-candidate
        // provenance mask. Native variables must retain their source type
        // when this call boxes them for ordinary multi dispatch.
        let saved = std::mem::replace(&mut self.literal_native_args, call.native_args);
        let saved_static = std::mem::take(&mut self.static_call_args);
        let armed = self.trir_gen_arm(call.name);
        // Only an `is rw` parameter was handed a container, so only then do
        // the arguments need keeping for the read-back below.
        let kept = (rw_mask != 0).then(|| args.clone());
        // #11275: an lvalue-method builtin writes its target back by name, so
        // a file-scope lexical this routine captured (one of its free
        // variables) must be bound to its compunit cell for the call, or the
        // write lands on the caller's same-named variable.
        let unit_redirect = Self::lvalue_writeback_arg_index(&name, args.len())
            .and_then(|i| args.get(i))
            .map(Value::to_string_value)
            .filter(|target| {
                chunk
                    .outers
                    .iter()
                    .any(|o| o.name.as_str() == target.as_str())
            })
            .and_then(|target| self.bind_lvalue_unit_redirect(&target));
        let result = match self.trir_declared_amp_callable(chunk, call.name) {
            Some(callable) => self.vm_call_sub_value(callable, args),
            None => match self.trir_user_routine_shadowing_builtin(&name, &args) {
                Ok(Some(def)) => self.call_routine_def(&def, args),
                Ok(None) => self.call_function(&name, args),
                Err(e) => Err(e),
            },
        };
        self.end_lvalue_unit_redirect(unit_redirect);
        self.trir_gen_settle(chunk, site, armed);
        self.literal_native_args = saved;
        self.static_call_args = saved_static;
        // Read the containers back, so an `is rw` parameter's write lands in
        // this frame's slot -- also when the callee died after assigning it
        // (`try f($n)`): rakudo aliases the container, so the write stands.
        let args = kept.unwrap_or_default();
        for (i, arg) in call.args.iter().enumerate().take(args.len()) {
            let ValueView::ContainerRef(cell) = args[i].view() else {
                continue;
            };
            let inner = cell.load();
            match arg {
                TrArg::Native(s, kind) => {
                    if let Some(n) = kind.unbox_native(&inner) {
                        self.trir.nl[nbase + *s as usize] = n;
                    }
                }
                TrArg::Ref(s, kind) => {
                    if let Some(n) = kind.unbox_native(&inner) {
                        let r = self.trir.nl[nbase + *s as usize] as usize;
                        self.trir.nl[r] = n;
                    }
                }
                TrArg::Obj(s) => self.trir.ol[obase + *s as usize] = inner,
                TrArg::Value(_) | TrArg::Outer(_) => {}
            }
        }
        let result = result?;
        self.push_trir_result(result, call.result);
        Ok(Some(()))
    }

    /// Execute a `MethodGen` site: pop the arguments and the receiver, and
    /// dispatch the method through the ordinary method dispatch.
    pub(super) fn exec_trir_method_call(
        &mut self,
        chunk: &TrChunk,
        site: u32,
    ) -> Result<(), RuntimeError> {
        let m = &chunk.methods[site as usize];
        self.trir_adopt_call_line(m.line);
        let n = m.arity as usize;
        let base = self.trir.os.len().saturating_sub(n);
        // `use fatal`: the method-call arms' argument check (the receiver
        // sits below the arguments and is not one of them).
        self.explode_if_fatal_failure_in_arg_values("", &self.trir.os[base..])?;
        let args: Vec<Value> = self.trir.os.drain(base..).collect();
        let target = self.opop();
        let name = m.name.resolve();
        // `CallMethod`'s own rendering of an itemized receiver (`$[1, 2]`),
        // which the by-value dispatch does not know about.
        if name == "raku"
            && n == 0
            && crate::builtins::methods_0arg::raku_repr::raku_scalar_itemized(&target)
            && let Some(rendered) = self.raku_repr_with_dispatch(&target)
        {
            self.trir.os.push(Value::str(rendered));
            return Ok(());
        }
        // `.NFC` / `.NFD` / `.NFKC` / `.NFKD` on a `Str` (JSON::Fast's
        // `str-escape` takes `.NFD` of every key and string value it
        // encodes): the handler the method table's `Str` row names, past the
        // guards of the pure-scalar lane below (an augmented `Str` method, a
        // user `^find_method`), without the general native lookup.
        if n == 0
            && let Some(handler) =
                crate::builtins::method_table::scalars::unicode::normalization_handler(&name)
            && matches!(target.view(), ValueView::Str(_))
            && !crate::runtime::find_method_intercept::any_user_find_method()
            && !self.native_lever_a_user_override_sym(&target, m.name)
            && let Some(result) = handler(&target, &[])
        {
            self.dispatch.method_dispatch_pure = true;
            self.trir.os.push(Self::hllize_value(result?));
            return Ok(());
        }
        // A pure native method on an immutable scalar (`$str.Numeric` in
        // JSON::Fast's `parse-numeric`) takes the lane the VM's `CallMethod`
        // takes for the same receiver, with the same guards (an augmented
        // `Str` method, a junction argument, a method with its own dispatch
        // branch); anything else takes the general dispatch below.
        if let Some(result) = self.try_env_pure_scalar_native_dispatch(
            "trirmethod",
            &target,
            &name,
            m.name,
            &args,
            None,
            false,
        ) {
            self.trir.os.push(Self::hllize_value(result?));
            return Ok(());
        }
        let v = self.call_method_with_values(target, &name, args)?;
        // Raku method call sites HLL-ize their result, as `CallMethod` does
        // (`hllize_method_return`): a raw `VMHash` handed back by a method
        // reads as a `Hash` to the caller, in the JIT tier as in the VM.
        self.trir.os.push(Self::hllize_value(v));
        Ok(())
    }

    /// The user routine a generic call site names when that name is also a
    /// built-in routine's (`my sub parse-base(...)` beside the core
    /// `parse-base`). `call_function` is the built-in funnel: its arms answer
    /// a built-in name before any user routine is consulted, so a TRIR body
    /// calling its own `parse-base` reached the core one. The VM's call op
    /// resolves the declared routine first (`find_compiled_function_memo`);
    /// this is that order for `CallGen`. `None` for a name no user routine
    /// declares, which keeps every other call on the funnel unchanged.
    // Cost: O(1) for a name that is not a built-in's or that no user routine
    // declares; otherwise one candidate resolution, O(c * p), c = the name's
    // candidates, p = their parameters.
    fn trir_user_routine_shadowing_builtin(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Option<std::sync::Arc<crate::ast::FunctionDef>>, RuntimeError> {
        if !Self::is_builtin_function(name) || !self.has_function(name) {
            return Ok(None);
        }
        self.resolve_function_with_types(name, args)
    }

    /// Which of the routine named `name`'s first 64 positional parameters are
    /// `is rw` or sigilless, as a bitmask — the arguments a generic call must hand over as
    /// containers so the callee's write reaches this frame's slot.
    ///
    /// `0` for everything this cannot resolve to a routine: a builtin or an
    /// interpreter hook. That is the right default — those take values, and
    /// handing one a container is what broke `nativecast` and every `proto`
    /// candidate's type check. A multi contributes the positions where any
    /// of its candidates declares `is rw`: the dispatcher only admits an
    /// `is rw` candidate for a writable argument, so a value there would rule
    /// that candidate out (`multi k($a, $p is rw)` called as `k($x, $r)`).
    // Cost: O(c·p) amortized, c = candidates (memoized per registry
    // generation), p = their positional parameters.
    fn trir_callee_rw_mask(&mut self, name: &str) -> u64 {
        let mut mask = self
            .resolve_function(name)
            .map_or(0, |def| Self::rw_positional_mask(&def));
        let sym = crate::symbol::Symbol::intern(name);
        for cand in self
            .resolve_all_multi_candidates_cached_sym(name, sym)
            .iter()
        {
            mask |= Self::rw_positional_mask(cand);
        }
        mask
    }

    /// The bits of `def`'s first 64 positional parameters that bind the
    /// argument's container: `is rw`, and a sigilless (`\x`) parameter, which
    /// is implicitly raw and aliases a variable handed to it (as the untyped
    /// call's `WrapVarRef` lets it).
    // Cost: O(p), p = the routine's parameters.
    fn rw_positional_mask(def: &crate::ast::FunctionDef) -> u64 {
        let mut mask = 0u64;
        let mut positional = 0usize;
        for pd in &def.param_defs {
            if pd.named {
                continue;
            }
            if positional >= 64 {
                break;
            }
            if pd.traits.iter().any(|t| t == "rw") || (pd.sigilless && !pd.slurpy && !pd.onearg) {
                mask |= 1 << positional;
            }
            positional += 1;
        }
        mask
    }

    /// Put a call's result on the bank the compiler expects it on.
    pub(super) fn push_trir_result(&mut self, v: Value, kind: TrKind) {
        match kind {
            TrKind::Int => self.trir.ns.push(v.as_int().unwrap_or(0)),
            TrKind::Num => self.trir.ns.push(v.to_f64().to_bits() as i64),
            TrKind::Obj => self.trir.os.push(v),
        }
    }
}
