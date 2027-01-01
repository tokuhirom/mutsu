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
    /// Execute a `CallTr` site. `Ok(None)` means the callee could not be
    /// served after all (it has been replaced, or wrapped), which bails the
    /// whole chunk.
    /// Adopt a call site's recorded source line as the current line
    /// (`TrInnerCall::line`); a site with none leaves it as it is.
    // Cost: O(1).
    #[inline(always)]
    pub(super) fn trir_adopt_call_line(&mut self, line: u32) {
        if line != 0 {
            self.cur_source_line = i64::from(line);
        }
    }

    // Out of line: inlined into the op loop, it costs every op registers (#24457).
    #[inline(never)]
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
        // ADR-0110 §3.3's run-time guard, as on the outermost door.
        if self.dispatch.any_routine_wrapped() && self.routine_is_wrapped_mut(call.name.as_str()) {
            return Ok(None);
        }
        if !link.current_in(compiled_fns) {
            return Ok(None);
        }
        // Its loops have moved to a kernel: call it by name, as bytecode.
        if !link.chunk.loop_heat.admits() {
            return self.exec_trir_generic_call(chunk, site, frame, compiled_fns);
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
        // A junction threads the call, which the generic dispatch does.
        let mut next = os_base;
        for (arg, p) in call.args.iter().zip(callee.params.iter()) {
            let held = match arg {
                TrArg::Obj(s) => self.trir.ol.get(frame.obase as usize + *s as usize),
                TrArg::Value(TrKind::Obj) => {
                    next += 1;
                    self.trir.os.get(next - 1)
                }
                _ => None,
            };
            if p.threads_junction() && held.is_some_and(Value::passes_junction) {
                return self.exec_trir_generic_call(chunk, site, frame, compiled_fns);
            }
        }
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
            // A read-only parameter binds the argument's VALUE, as the
            // general binder and the other doors do: a boxed argument can
            // still be a container (`nqp::atpos` on a `$!reified` view hands
            // out the element's Scalar). A sigilless parameter that is not
            // read at entry binds the container itself (#20991).
            if !p.is_rw && p.kind == TrKind::Obj && (!p.sigilless || p.value_at_entry) {
                let held = &self.trir.ol[cob + slot];
                if held.as_varref().is_some() || held.as_container_ref().is_some() {
                    let v = super::entry::deref_cell(held.unwrap_varref());
                    self.trir.ol[cob + slot] = v;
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
    // Out of line: inlined into the op loop, it costs every op registers (#24457).
    #[inline(never)]
    pub(super) fn exec_trir_generic_call(
        &mut self,
        chunk: &TrChunk,
        site: u32,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> Result<Option<()>, RuntimeError> {
        let call = &chunk.calls[site as usize];
        self.trir_adopt_call_line(call.line);
        // A sibling `my sub` of the routine that declared this one (ADR-0113)
        // is in no registry: the name denotes it, as the bytecode chunk's
        // `lexical_routines` say, and its chunk runs linked when it has one.
        let lexical = chunk
            .lexical_routine(call.name)
            .and_then(|r| self.lexicals.frame_lexical_routines.get(&r).cloned());
        let family = match lexical {
            Some(_) => None,
            None => chunk
                .lexical_routine(call.name)
                .and_then(|r| Some((r, self.lexical_family(r)?))),
        };
        let linked = match &lexical {
            None if family.is_some() => super::gen_link::GenOutcome::NotLinked,
            Some(target) => self.try_trir_frame_lexical_link(call, frame, target, compiled_fns)?,
            None => match self.try_trir_forward_link(call, frame, compiled_fns)? {
                super::gen_link::GenOutcome::NotLinked => {
                    self.try_trir_gen_link(chunk, site, call, frame, compiled_fns)?
                }
                done => done,
            },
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
        // ADR-21203: name resolution first sees the callee here (the `is rw`
        // probe below reads the function table directly).
        if lexical.is_none() && family.is_none() {
            self.materialize_pending_base(crate::runtime::dispatch_resolve::function_key_base_sym(
                call.name,
            ));
        }
        // A linked routine without a chunk takes values only.
        let untyped = match &lexical {
            None if family.is_none() => self.trir_untyped_link(chunk, site),
            _ => None,
        };
        // Only a by-variable argument can be handed over as a container, so a
        // call whose arguments are all already-evaluated values needs no
        // signature lookup at all — which is most of them (`die "..."`).
        let takes = if untyped.is_some() || !call.args.iter().any(|a| !matches!(a, TrArg::Value(_)))
        {
            ContainerArgs::default()
        } else if let Some(target) = &lexical {
            target
                .def
                .as_deref()
                .map_or_else(ContainerArgs::default, ContainerArgs::of)
        } else if let Some((_, family)) = &family {
            family
                .candidates()
                .iter()
                .fold(ContainerArgs::default(), |takes, def| {
                    takes.or(ContainerArgs::of(def))
                })
        } else if call.name.as_str() == crate::lvalue_call::ASSIGN_METHOD {
            // `$s.m = v`: a method with a raw invocant writes `$s` itself.
            // An object's accessor writes the object, a value will do.
            match &call.args[0] {
                TrArg::Obj(s) if !self.trir.ol[obase + *s as usize].is_instance_value() => {
                    ContainerArgs { any: 1, native: 1 }
                }
                _ => ContainerArgs::default(),
            }
        } else {
            self.trir_callee_container_args(call.name.as_str())
        };
        let mut args: Vec<Value> = vec![Value::NIL; call.args.len()];
        for (i, arg) in call.args.iter().enumerate().rev() {
            // A native variable held as an object (`my str $s`) is a value to
            // a raw parameter, as one in a register is (#25797).
            let native = i < 16 && call.native_args >> i & 1 == 1;
            let wants_container = if native {
                takes.native_at(i)
            } else {
                takes.boxed_at(i)
            };
            // One variable is one container, however often it is passed.
            if wants_container
                && let Some(same) = (i + 1..args.len()).find(|&later| {
                    args[later].is_container_ref() && passes_same_slot(arg, &call.args[later])
                })
            {
                args[i] = args[same].clone();
                continue;
            }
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
                    if takes.native_at(i) && !chunk.is_readonly_param_slot(*s, *kind) {
                        v.into_container_ref()
                    } else {
                        v
                    }
                }
                TrArg::Ref(s, kind) => {
                    let r = self.trir.nl[nbase + *s as usize] as usize;
                    let v = kind.box_native(self.trir.nl[r]);
                    if takes.native_at(i) {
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
            // The container carries its variable's name, which the parameter
            // answers for `.VAR.name`.
            if args[i].is_container_ref()
                && let Some((_, name)) = call.arg_names.iter().find(|(at, _)| *at as usize == i)
            {
                crate::value::name_container_cell(&args[i], name.as_str());
            }
        }
        // Borrowed from the interner: `resolve()` would allocate a `String`
        // per call.
        let name = call.name.as_str();
        // The call site's multi-candidate provenance mask, as
        // `exec_call_func_op` builds it: native variables must retain their
        // source type when this call boxes them for ordinary multi dispatch.
        let call_site = crate::runtime::call_site::CallSite {
            literal_native_args: call.native_args,
            ..crate::runtime::call_site::CallSite::none()
        };
        if let Some(cf) = &untyped {
            match self.call_trir_untyped_link(call.name, cf, args, &call_site) {
                Ok(result) => return self.finish_trir_generic_call(result?, call.result),
                Err(declined) => args = declined,
            }
        }
        // Only an `is rw` parameter was handed a container, so only then do
        // the arguments need keeping for the read-back below.
        let kept = (takes.any != 0).then(|| args.clone());
        let result = match &lexical {
            None if let Some((r, family)) = &family => {
                self.call_lexical_family_values((*r, family), args, compiled_fns, &call_site)
            }
            Some(target) => {
                // The sibling runs in this frame's declaring activation when
                // this frame is a frame-lexical one (`TrFrame::activation`).
                self.trir.pending_activation = frame.frame_lexical.then_some(frame.activation);
                let r = self.call_frame_lexical_target(
                    None,
                    target,
                    args,
                    None,
                    compiled_fns,
                    &call_site,
                );
                self.trir.pending_activation = None;
                r
            }
            None => {
                let armed = self.trir_gen_arm(call.name);
                // #11275: an lvalue-method builtin writes its target back by
                // name, so a file-scope lexical this routine captured (one of
                // its free variables) must be bound to its compunit cell for
                // the call, or the write lands on the caller's same-named
                // variable.
                let unit_redirect = Self::lvalue_writeback_arg_index(name, args.len())
                    .and_then(|i| args.get(i))
                    .map(Value::to_string_value)
                    .filter(|target| {
                        chunk
                            .outers
                            .iter()
                            .any(|o| o.name.as_str() == target.as_str())
                    })
                    .and_then(|target| self.bind_lvalue_unit_redirect(&target));
                let amp = self.trir_declared_amp_callable(chunk, call.name);
                // The generic call below binds a junction as it is.
                let threaded = if amp.is_none() && args.iter().any(Value::passes_junction) {
                    self.autothread_family_call_by_name(name, &args)
                } else {
                    Ok(None)
                };
                let result = match amp {
                    Some(callable) => self.vm_call_sub_value(callable, args),
                    None if !matches!(threaded, Ok(None)) => {
                        threaded.map(|result| result.unwrap_or(Value::NIL))
                    }
                    None => match self.trir_user_routine_shadowing_builtin(name, &args, &call_site)
                    {
                        Ok(Some(def)) => self.call_routine_def_at(&def, args, &call_site),
                        Ok(None) => self.call_function_at(name, args, &call_site),
                        Err(e) => Err(e),
                    },
                };
                self.end_lvalue_unit_redirect(unit_redirect);
                self.trir_gen_settle(chunk, site, armed);
                result
            }
        };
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
        self.finish_trir_generic_call(result?, call.result)
    }

    /// Take the `result` of a call made out of TRIR back onto the bank `kind`.
    // Cost: O(1).
    fn finish_trir_generic_call(
        &mut self,
        result: Value,
        kind: TrKind,
    ) -> Result<Option<()>, RuntimeError> {
        if crate::value::failure_class::any_new_failure() {
            self.stamp_new_failures();
        }
        self.push_trir_result(result, kind);
        Ok(Some(()))
    }

    /// Answer a `MethodGen` site whose call is a pure 0-argument method of the
    /// inert scalar on top of the stack, replacing it by the result. `false`
    /// leaves the stack as it was.
    // Cost: as `trir_scalar_row_lane`.
    // Out of line: inlined into the op loop, it costs every op registers (#24457).
    #[inline(never)]
    pub(super) fn trir_scalar_method(&mut self, chunk: &TrChunk, site: u32) -> bool {
        let m = &chunk.methods[site as usize];
        if m.arity != 0 {
            return false;
        }
        let Some(target) = self.trir.os.pop() else {
            return false;
        };
        let answer = self.trir_scalar_row_lane(
            &chunk.method_sites,
            chunk.methods.len(),
            site as usize,
            &target,
            m.name,
        );
        let answered = matches!(answer, Some(Ok(_)));
        self.trir.os.push(match answer {
            Some(Ok(value)) => Self::hllize_value(value),
            _ => target,
        });
        answered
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
        let args: Vec<Value> = self.trir.os.drain(base..).collect();
        let target = self.opop();
        // Borrowed from the interner, not `resolve()`d: that allocated a
        // `String` on every method call out of TRIR.
        let name = m.name.as_str();
        // `CallMethod`'s own rendering of an itemized receiver (`$[1, 2]`),
        // which the by-value dispatch does not know about.
        if name == "raku"
            && n == 0
            && crate::builtins::methods_0arg::raku_repr::raku_scalar_itemized(&target)
            && let Some(rendered) = self.raku_repr_with_dispatch(&target)?
        {
            self.trir.os.push(Value::str(rendered));
            return Ok(());
        }
        // Every other method TRIR admits reads its receiver's value
        // (`VALUE_METHODS`), so a receiver that arrives as a container (an
        // element's Scalar from `nqp::atpos` on a `$!reified` view) is read
        // through, as the VM's `CallMethod` reads it (#20991). `raku` and
        // `gist` render a container's itemization, so they see it as it is.
        let target = if !matches!(name, "raku" | "gist")
            && (target.as_container_ref().is_some() || target.as_varref().is_some())
        {
            super::entry::deref_cell(target.unwrap_varref())
        } else {
            target
        };
        // The roles that `does` composed onto an array or a hash answer first,
        // as the VM's `CallMethod` asks them (ADR-20967).
        let target = Self::aggregate_current_view(&target).unwrap_or(target);
        // A 0-argument call on an inert scalar (`$s.chars`): the method-table
        // row the site remembers, as the VM's scalar-row front answers it
        // (#18209).
        if n == 0
            && let Some(result) = self.trir_scalar_row_lane(
                &chunk.method_sites,
                chunk.methods.len(),
                site as usize,
                &target,
                m.name,
            )
        {
            self.trir.os.push(Self::hllize_value(result?));
            return Ok(());
        }
        // `.key` / `.value` of a plain Pair (JSON::Fast's `pretty-associative`
        // reads both of every pair): the built-in row, as the VM's
        // pair-accessor lane answers it, without the general dispatch.
        if n == 0
            && let Some(result) = self.pair_accessor_by_value(&target, m.name)
        {
            self.trir.os.push(Self::hllize_value(result?));
            return Ok(());
        }
        // `.NFC` / `.NFD` / `.NFKC` / `.NFKD` on a `Str` (JSON::Fast's
        // `str-escape` takes `.NFD` of every key and string value it
        // encodes): the handler the method table's `Str` row names, past the
        // guards of the pure-scalar lane below (an augmented `Str` method, a
        // user `^find_method`), without the general native lookup.
        if n == 0
            && let Some(handler) =
                crate::builtins::method_table::scalars::unicode::normalization_handler(name)
            && matches!(target.view(), ValueView::Str(_))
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
            name,
            m.name,
            &args,
            None,
            false,
        ) {
            self.trir.os.push(Self::hllize_value(result?));
            return Ok(());
        }
        // A pure row reached through the general dispatch (`Int.Str`) answers a
        // resumable warning as an unwinding signal; settle it here, or the
        // routine boundary applies its resume value as a `return` and the
        // warning is lost (#20654).
        let answer = self.call_method_with_values(target, name, args);
        let v = self.settle_native_warning(answer)?;
        // Raku method call sites HLL-ize their result, as `CallMethod` does
        // (`hllize_method_return`): a raw `VMHash` handed back by a method
        // reads as a `Hash` to the caller, in the JIT tier as in the VM.
        self.trir.os.push(Self::hllize_value(v));
        Ok(())
    }

    /// The user routine a generic call site names when that name is also a
    /// built-in routine's (`my sub parse-base(...)` beside the core
    /// `parse-base`, a routine-nested `sub emit` beside the core `emit`).
    /// `call_function` is the built-in funnel: its arms answer a built-in
    /// name before any user routine is consulted, so a TRIR body calling its
    /// own `parse-base` reached the core one. The VM's call op resolves the
    /// declared routine first (`find_compiled_function_memo`); this is that
    /// order for `CallGen`. The name test is every name a builtin arm
    /// answers, not only `BUILTIN_FUNCTION_NAMES` (`emit`, `first`, `take`
    /// have arms but are not on that list, #21045), less the core type
    /// coercers, which a same-named user sub does not shadow on the VM path
    /// either. `None` for a name no user routine declares, which keeps every
    /// other call on the funnel unchanged.
    // Cost: O(1) for a name that is not a built-in's or that no user routine
    // declares; otherwise one candidate resolution, O(c * p), c = the name's
    // candidates, p = their parameters.
    fn trir_user_routine_shadowing_builtin(
        &mut self,
        name: &str,
        args: &[Value],
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Option<std::sync::Arc<crate::ast::FunctionDef>>, RuntimeError> {
        if !Self::is_builtin_routine_name(name)
            || Self::name_is_core_type_coercer(name)
            || self.is_interpreter_handled_function(name)
            || !(self.has_function(name)
                // `multi await(Fut $f)`: a candidate that joins the core
                // routine's family declares no plain routine of the name.
                || self.has_multi_candidates_cached_sym(crate::symbol::Symbol::intern(name)))
        {
            return Ok(None);
        }
        self.resolve_function_with_types_at(name, args, site)
    }

    /// Which of the routine named `name`'s first 64 positional parameters bind
    /// a container: the arguments a generic call must hand over as containers
    /// so the callee's write reaches this frame's slot.
    ///
    /// None for everything this cannot resolve to a routine: a builtin or an
    /// interpreter hook. That is the right default — those take values, and
    /// handing one a container is what broke `nativecast` and every `proto`
    /// candidate's type check. A multi contributes the positions where any
    /// of its candidates declares `is rw`: the dispatcher only admits an
    /// `is rw` candidate for a writable argument, so a value there would rule
    /// that candidate out (`multi k($a, $p is rw)` called as `k($x, $r)`).
    // Cost: O(c·p) amortized, c = candidates (memoized per registry
    // generation), p = their positional parameters.
    fn trir_callee_container_args(&mut self, name: &str) -> ContainerArgs {
        // `++`/`--` reach a call only through a user `multi` of the operator;
        // its core candidates (`Mu:D $a is rw`, ...) bind the operand's
        // container, so the variable is handed over as one (#20869).
        let core_rw = u64::from(
            crate::runtime::native_increment_dispatch::IncrementOp::from_routine_name(name)
                .is_some(),
        );
        let mut takes = ContainerArgs {
            any: core_rw,
            native: core_rw,
        };
        if let Some(def) = self.resolve_function(name) {
            takes = takes.or(ContainerArgs::of(&def));
        }
        let sym = crate::symbol::Symbol::intern(name);
        for cand in self
            .resolve_all_multi_candidates_cached_sym(name, sym)
            .iter()
        {
            takes = takes.or(ContainerArgs::of(cand));
        }
        takes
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

/// Which of a call's first 64 positional arguments its callee binds as
/// containers, as bit masks.
#[derive(Clone, Copy, Default)]
struct ContainerArgs {
    /// `is rw`, `is raw`, a sigilless (`\x`) parameter, which is implicitly raw
    /// and aliases a variable handed to it (as the untyped call's `WrapVarRef`
    /// lets it), and every argument a `|c` or a `*@a is raw` takes.
    any: u64,
    /// The same for a native variable. It has no Scalar, so a raw parameter
    /// binds its value, which cannot be assigned to.
    native: u64,
}

impl ContainerArgs {
    // Cost: O(p), p = the routine's parameters.
    fn of(def: &crate::ast::FunctionDef) -> Self {
        let mut takes = Self::default();
        let mut positional = 0usize;
        for pd in def.param_defs.iter() {
            if pd.named {
                continue;
            }
            if positional >= 64 {
                break;
            }
            let raw = pd.traits.iter().any(|t| t == "raw");
            if crate::value::signature::is_capture_param(pd) || (pd.slurpy && raw) {
                let rest = u64::MAX << positional;
                return takes.or(Self {
                    any: rest,
                    native: rest,
                });
            }
            let bit = 1 << positional;
            if pd.traits.iter().any(|t| t == "rw") {
                takes.any |= bit;
                takes.native |= bit;
            } else if raw || (pd.sigilless && !pd.slurpy && !pd.onearg) {
                takes.any |= bit;
            }
            positional += 1;
        }
        takes
    }

    // Cost: O(1).
    fn or(self, other: Self) -> Self {
        Self {
            any: self.any | other.any,
            native: self.native | other.native,
        }
    }

    // Cost: O(1).
    fn boxed_at(self, argument: usize) -> bool {
        self.any >> argument.min(63) & 1 == 1
    }

    // Cost: O(1).
    fn native_at(self, argument: usize) -> bool {
        self.native >> argument.min(63) & 1 == 1
    }
}

/// Whether two arguments pass the same variable of the calling frame.
// Cost: O(1).
fn passes_same_slot(a: &TrArg, b: &TrArg) -> bool {
    match (a, b) {
        (TrArg::Native(a, _), TrArg::Native(b, _))
        | (TrArg::Ref(a, _), TrArg::Ref(b, _))
        | (TrArg::Obj(a), TrArg::Obj(b)) => a == b,
        _ => false,
    }
}
