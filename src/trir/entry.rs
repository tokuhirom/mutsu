//! Entering and leaving a TRIR routine from the ordinary VM.
//!
//! Two doors. [`Interpreter::exec_call_trir_site`] is ADR-0110 §3.3's static
//! call linkage: the call site resolved the callee at compile time and the
//! arguments are read straight out of the caller's frame slots, so there is
//! no name, no dispatch key, no binder and no pushed argument. The other,
//! [`Interpreter::try_call_trir`], is §4's generic prologue for a `CallFunc`
//! that reaches a TRIR routine by name with its arguments on the VM stack.
//!
//! Declining is free everywhere: every `None` below leaves the VM state
//! exactly as it was, and the caller takes its ordinary path.

use super::exec::TrOutcome;
use super::frame::TrFrame;
use super::{TrChunk, TrKind};
use crate::opcode::{CompiledCode, CompiledFns, CompiledFunction};
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};
use crate::vm::vm_scalar_param_bind::{ScalarParamBind, apply_scalar_param_bind};

/// Where a native `is rw` parameter's result goes when the routine returns.
#[derive(Clone, Copy)]
enum RwTarget {
    /// A caller frame slot holding the value directly.
    Slot(u32, TrKind),
    /// A caller frame slot holding a shared container cell; the write goes
    /// through the cell, so no env mirror is needed.
    Cell(u32, TrKind),
}

/// One bound `is rw` parameter at the OUTER boundary: the spill slot holding
/// its value for the duration of the call, and where it goes back.
type RwPlan = ([(u16, RwTarget); 4], usize);

pub(crate) use crate::trir_ir::trir_body_package;

impl Interpreter {
    /// Execute a compile-time-resolved TRIR call site (ADR-0110 §3.3).
    ///
    /// `None` means the site could not be served — the callee has been
    /// replaced or wrapped since it was resolved, or an argument has a shape
    /// the chunk's proof does not cover. The caller then takes the cold
    /// by-name fallback, which reproduces the untyped call site exactly.
    pub(crate) fn exec_call_trir_site(
        &mut self,
        site: &crate::trir::TrCallSite,
        compiled_fns: &CompiledFns,
        caller_code: &CompiledCode,
    ) -> Option<Result<Value, RuntimeError>> {
        // ADR-0110 §3.3's run-time guard. A `.wrap`ped routine must reach its
        // wrapper, which a statically linked call site would step straight
        // past; the emptiness test costs nothing in a program that has never
        // wrapped anything.
        if self.dispatch.any_routine_wrapped() && self.routine_is_wrapped_mut(site.name.as_str()) {
            return None;
        }
        if !site.link.current_in(compiled_fns) || !site.link.chunk.loop_heat.admits() {
            return None;
        }
        let chunk = site.link.chunk.clone();
        if chunk.params.len() != site.arg_slots.len() {
            return None;
        }
        let pkg = site.link.pkg;
        self.run_trir_from_outside(&chunk, pkg, None, compiled_fns, |me, frame, err| {
            me.trir_bind_from_slots(&chunk, frame, site, caller_code, err)
        })
    }

    /// Run `cf`'s chunk with the arguments at `stack[args_base..]`.
    ///
    /// On `Some`, the arguments have been consumed (the stack is truncated
    /// back to `args_base`), exactly as the light call path consumes them.
    pub(crate) fn try_call_trir(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
        caller_code: Option<&CompiledCode>,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<Value, RuntimeError>> {
        self.try_call_trir_as(cf, args_base, caller_code, compiled_fns, false)
    }

    /// [`Self::try_call_trir`], saying whether the call is a frame-lexical
    /// routine's lexical call (ADR-0113), whose free variables are its
    /// declaring activation's (`TrFrame::frame_lexical`).
    pub(crate) fn try_call_trir_as(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
        caller_code: Option<&CompiledCode>,
        compiled_fns: &CompiledFns,
        frame_lexical: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        self.try_call_trir_chunk(
            cf,
            false,
            args_base,
            caller_code,
            compiled_fns,
            frame_lexical,
        )
    }

    /// [`Self::try_call_trir`] for a multi call whose dispatch already chose
    /// `cf`: runs its `multi_trir` chunk (#22600).
    // Cost: O(a) binds plus the chunk's body.
    pub(crate) fn try_call_multi_winner_trir(
        &mut self,
        cf: &CompiledFunction,
        args_base: usize,
        caller_code: Option<&CompiledCode>,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<Value, RuntimeError>> {
        self.try_call_trir_chunk(cf, true, args_base, caller_code, compiled_fns, false)
    }

    /// Run `cf`'s `trir` chunk, or its `multi_trir` one when `multi`.
    // Cost: O(a) binds plus the chunk's body.
    fn try_call_trir_chunk(
        &mut self,
        cf: &CompiledFunction,
        multi: bool,
        args_base: usize,
        caller_code: Option<&CompiledCode>,
        compiled_fns: &CompiledFns,
        frame_lexical: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        // The caller's declaring activation, when a frame-lexical TRIR frame
        // calls this sibling (`TrFrame::activation`); taken on every path.
        let inherited_activation = self.trir.pending_activation.take();
        // A routine a parkable frame's call site armed runs as bytecode, whose
        // body loop can join the chain of parkable frames (ADR-19820 §5).
        // Every caller resolved `cf` past its wrap chain already (see
        // `any_scope_routine_prototype`), so only a pending scope prototype
        // keeps the chunk out here.
        // A chunk checks its value once its frame is gone, where a return type
        // the routine's unit hides would name the calling block's (#23541).
        if self.unit_hides_type_of(&cf.code, cf.return_type.as_deref()) {
            return None;
        }
        if self.dispatch.any_scope_routine_prototype() || self.async_state.task_routine_call_armed()
        {
            return None;
        }
        // A chunk's by-name calls resolve in the registry as it stands, and a
        // unit-level routine does not see a mainline block's routines there
        // (`enter_routine_view`): the light frame installs its view.
        if self.lexicals.has_block_routine_shadows() {
            return None;
        }
        let chunk = if multi { &cf.multi_trir } else { &cf.trir };
        let chunk = chunk.as_ref()?;
        #[cfg(feature = "jit")]
        let kernel_ran = || cf.code.jit.loop_kernels.any_ran();
        #[cfg(not(feature = "jit"))]
        let kernel_ran = || false;
        if !chunk.loop_heat.admits_or_judges(kernel_ran) {
            return None;
        }
        let chunk = chunk.clone();
        chunk.note_def_file(cf);
        if self.stack.len() - args_base != chunk.params.len() {
            return None;
        }
        let pkg = trir_body_package(cf);
        // An imported routine's body runs in its own compilation unit, whose
        // private routines and operators its by-name calls resolve among.
        let saved_unit = self.enter_compilation_unit(cf);
        let out = self.run_trir_from_outside(
            &chunk,
            pkg,
            frame_lexical.then_some(inherited_activation),
            compiled_fns,
            |me, frame, err| me.trir_bind_from_stack(&chunk, frame, args_base, caller_code, err),
        );
        self.current_unit = saved_unit;
        let out = out?;
        self.stack.truncate(args_base);
        Some(out)
    }

    /// Open a frame, let `bind` fill it, run the chunk, write back the
    /// `is rw` parameters, and close the frame — on every exit path.
    ///
    /// Shared by both doors so the frame bookkeeping exists once.
    fn run_trir_from_outside(
        &mut self,
        chunk: &TrChunk,
        pkg: Option<Symbol>,
        frame_lexical: Option<Option<u32>>,
        compiled_fns: &CompiledFns,
        bind: impl FnOnce(&mut Self, TrFrame, &mut Option<RuntimeError>) -> Option<RwPlan>,
    ) -> Option<Result<Value, RuntimeError>> {
        // The frame carries one SPILL slot per `is rw` parameter above its own
        // native slots: the caller's variable lives in a `Value`, which has no
        // index a reference could name, so its value is copied into a spill,
        // the parameter is pointed at the spill, and the spill is copied back
        // below. That is copy-in/copy-out again — but expressed as a reference,
        // so a callee that passes the parameter on writes the same place.
        // A TRIR body counts no lines, so under the profiler every door
        // declines and the body runs as bytecode, whose line hooks count it
        // (#18080; `tests/profile_counts.rs`). One flag load otherwise.
        if crate::vm::vm_poll::profiler_armed() {
            return None;
        }
        // A `callframe(N).my` reader needs every frame's lexicals by name,
        // which a TRIR frame keeps in registers (#21699).
        if crate::opcode::callframe_possible() {
            return None;
        }
        let spills = chunk.params.iter().filter(|p| p.is_rw).count() as u16;
        let mut frame = self.trir.push_frame(chunk.n_native + spills, chunk.n_obj);
        // `Some(inherited)` for a frame-lexical routine: in its TRIR caller's
        // declaring activation when one handed it over, else in a fresh one
        // (entered from outside TRIR, it is no activation a live TRIR frame
        // names).
        if let Some(inherited) = frame_lexical {
            self.trir.enter_activation(&mut frame, inherited);
        }
        // A parameter check that threw (a subset's `where`) ends the call
        // with that exception; the general binder must not run it again.
        let mut bind_err = None;
        let Some((rw, rw_len)) = bind(self, frame, &mut bind_err) else {
            self.trir.pop_frame(frame);
            if let Some(e) = bind_err {
                return Some(Err(e));
            }
            super::stats::record(super::stats::TrirEntry::BindDeclined);
            return None;
        };
        // The body's own package, for the duration of the body only: seeding
        // the free variables resolves the callee's lexicals by name, and so
        // does every `CallGen` the body makes.
        let guard = pkg.map(|p| self.enter_package_guarded_sym(p));
        if !self.trir_seed_outers(chunk, frame) {
            drop(guard);
            self.trir.pop_frame(frame);
            super::stats::record(super::stats::TrirEntry::BindDeclined);
            return None;
        }
        let outcome = self.run_trir_routine(chunk, frame, compiled_fns);
        drop(guard);
        let result = match outcome {
            Ok(TrOutcome::Value(v)) => v,
            Ok(TrOutcome::Bail) => {
                // A checked op met a shape the compiler's proof did not cover.
                // The compiler only admits a bail-capable op where re-running
                // the routine from the beginning is equivalent to never having
                // started it, so the untyped path can take the call whole.
                self.trir.pop_frame(frame);
                super::stats::record(super::stats::TrirEntry::Bailed);
                return None;
            }
            // A body that dies after assigning an `is rw` parameter has
            // already written the caller's variable (rakudo aliases the
            // container), so the spills are copied back on this path too.
            Err(e) => {
                let writes = Self::trir_read_rw_spills(&self.trir, frame, &rw[..rw_len]);
                self.trir.pop_frame(frame);
                // The copy-back cannot fail the way the success path reports
                // (an internal invariant); the original error wins.
                let _ = self.trir_write_rw_spills(&writes[..rw_len]);
                return Some(Err(e));
            }
        };
        // Read the spills back BEFORE the frame is closed.
        let writes = Self::trir_read_rw_spills(&self.trir, frame, &rw[..rw_len]);
        self.trir.pop_frame(frame);
        if let Err(e) = self.trir_write_rw_spills(&writes[..rw_len]) {
            return Some(Err(e));
        }
        super::stats::record(super::stats::TrirEntry::Completed);
        Some(Ok(result))
    }

    /// The final value of each `is rw` spill slot, read before the frame is
    /// closed.
    // Cost: O(r), r = rw parameters (at most 4).
    fn trir_read_rw_spills(
        trir: &super::frame::TrStacks,
        frame: TrFrame,
        rw: &[(u16, RwTarget)],
    ) -> [(i64, RwTarget); 4] {
        let mut writes: [(i64, RwTarget); 4] = [(0, RwTarget::Slot(0, TrKind::Int)); 4];
        for (i, &(spill, target)) in rw.iter().enumerate() {
            writes[i] = (trir.nl[frame.nbase as usize + spill as usize], target);
        }
        writes
    }

    /// Copy the spilled `is rw` values back into the caller's variables.
    // Cost: O(r), r = rw parameters (at most 4).
    fn trir_write_rw_spills(&mut self, writes: &[(i64, RwTarget)]) -> Result<(), RuntimeError> {
        for &(raw, target) in writes {
            match target {
                RwTarget::Cell(slot, kind) => {
                    let v = kind.box_native(raw);
                    if let ValueView::ContainerRef(cell) = self.locals[slot as usize].view() {
                        *cell.lock().unwrap_or_else(|e| e.into_inner()) = v;
                    } else {
                        // The bind pass proved this slot held a cell — an
                        // internal invariant, so report rather than panic
                        // (#8186).
                        return Err(RuntimeError::new(
                            "internal error: a TRIR `is rw` slot lost its container".to_string(),
                        ));
                    }
                }
                RwTarget::Slot(slot, kind) => self.locals[slot as usize] = kind.box_native(raw),
            }
        }
        Ok(())
    }

    /// Bind the parameters of a statically resolved call site from the
    /// caller's own frame slots.
    fn trir_bind_from_slots(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        site: &crate::trir::TrCallSite,
        caller_code: &CompiledCode,
        err: &mut Option<RuntimeError>,
    ) -> Option<RwPlan> {
        let mut rw = [(0u16, RwTarget::Slot(0, TrKind::Int)); 4];
        let mut rw_len = 0usize;
        let mut next_spill = chunk.n_native;
        for (i, p) in chunk.params.iter().enumerate() {
            let caller_slot = site.arg_slots[i];
            if p.is_rw {
                if rw_len == rw.len() {
                    return None;
                }
                // Two `is rw` parameters bound to the SAME caller variable
                // (`f($p, $p)`) share one container on the untyped path, so a
                // write through one is visible to the other inside the body.
                // Two spills cannot reproduce that, so decline.
                if rw[..rw_len].iter().any(|(_, t)| {
                    matches!(t, RwTarget::Slot(s, _) | RwTarget::Cell(s, _) if *s == caller_slot)
                }) {
                    return None;
                }
                let (raw, target) = self.bind_rw_slot(caller_slot, caller_code, p.kind)?;
                self.seed_rw_spill(frame, p.slot, next_spill, raw);
                rw[rw_len] = (next_spill, target);
                next_spill += 1;
                rw_len += 1;
                continue;
            }
            let idx = caller_slot as usize;
            // Every argument here is a caller variable, which a sigilless
            // parameter would bind as a container -- indistinguishably from
            // its value only when the body reads it before any effect.
            if (p.sigilless && !p.value_at_entry) || idx >= self.locals.len() {
                return None;
            }
            if let Some(cell) = self.trir_captured_cell(caller_code, idx) {
                self.locals[idx] = cell;
            }
            let val = deref_cell(&self.locals[idx]);
            self.bind_ro_param(frame, p, &val, err)?;
        }
        Some((rw, rw_len))
    }

    /// Bind the parameters of a by-name call from the VM stack.
    fn trir_bind_from_stack(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        args_base: usize,
        caller_code: Option<&CompiledCode>,
        err: &mut Option<RuntimeError>,
    ) -> Option<RwPlan> {
        let mut rw = [(0u16, RwTarget::Slot(0, TrKind::Int)); 4];
        let mut rw_len = 0usize;
        let mut next_spill = chunk.n_native;
        for (i, p) in chunk.params.iter().enumerate() {
            if p.is_rw {
                if rw_len == rw.len() {
                    return None;
                }
                // The argument is a `WrapVarRef`-tagged caller lexical; the
                // slot it names is the one to write back. A `u32::MAX` slot
                // is the compiler's "known not a local of this frame"
                // sentinel, not an index.
                let arg = &self.stack[args_base + i];
                if !matches!(arg.view(), ValueView::VarRef { .. }) {
                    return None;
                }
                let caller_slot = arg.varref_slot().filter(|s| *s != u32::MAX)?;
                if rw[..rw_len].iter().any(|(_, t)| {
                    matches!(t, RwTarget::Slot(s, _) | RwTarget::Cell(s, _) if *s == caller_slot)
                }) {
                    return None;
                }
                let (raw, target) = self.bind_rw_slot(caller_slot, caller_code?, p.kind)?;
                self.seed_rw_spill(frame, p.slot, next_spill, raw);
                rw[rw_len] = (next_spill, target);
                next_spill += 1;
                rw_len += 1;
                continue;
            }
            let arg = &self.stack[args_base + i];
            if p.sigilless && !p.value_at_entry {
                // A sigilless parameter read after an effect binds the
                // argument's container itself, as the linked-call door does
                // (#20991): every read of it is a method receiver or an
                // `nqp::` operand, which reads through the container then.
                // A by-variable argument has no container of its own to
                // bind here.
                if matches!(arg.view(), ValueView::VarRef { .. }) {
                    return None;
                }
                if arg.as_container_ref().is_some() {
                    let container = arg.clone();
                    self.bind_ro_param(frame, p, &deref_cell(&container), err)?;
                    self.trir.ol[frame.obase as usize + p.slot as usize] = container;
                    continue;
                }
            }
            let val = deref_cell(arg.unwrap_varref());
            self.bind_ro_param(frame, p, &val, err)?;
        }
        Some((rw, rw_len))
    }

    /// Put `raw` in the frame's spill slot and point the parameter at it.
    fn seed_rw_spill(&mut self, frame: TrFrame, param_slot: u16, spill: u16, raw: i64) {
        let nbase = frame.nbase as usize;
        self.trir.nl[nbase + spill as usize] = raw;
        self.trir.nl[nbase + param_slot as usize] = (nbase + spill as usize) as i64;
    }

    /// Bind one read-only parameter, mirroring the general binder's
    /// admissions: an `Int` or a `Bool` (which does `Int`) for a native
    /// `int`, only a `Num` for a native `num` (an `Int` does not unbox to a
    /// native number: raku dies "This type cannot unbox to a native number"),
    /// an actual string for a native `str`. A bare type object, a `BigInt` outside `int`'s range and
    /// everything else decline, so the untyped path raises the error the
    /// program should see.
    pub(super) fn bind_ro_param(
        &mut self,
        frame: TrFrame,
        p: &crate::trir::TrParam,
        val: &Value,
        err: &mut Option<RuntimeError>,
    ) -> Option<()> {
        self.bind_ro_param_known(frame, p, val, false, err)
    }

    /// [`Self::bind_ro_param`], told whether the value is already known to
    /// satisfy the constraint's base type (`uni_accepts_by_own_type` said
    /// so), in which case the type tables are not asked a second time. The
    /// definedness smiley is still checked.
    // Cost: O(1) plus the type check when `base_known` is false.
    pub(super) fn bind_ro_param_known(
        &mut self,
        frame: TrFrame,
        p: &crate::trir::TrParam,
        val: &Value,
        base_known: bool,
        err: &mut Option<RuntimeError>,
    ) -> Option<()> {
        match p.kind {
            TrKind::Int => {
                let n = match val.view() {
                    ValueView::Int(i) => i,
                    ValueView::Bool(b) => b as i64,
                    _ => return None,
                };
                self.trir.nl[frame.nbase as usize + p.slot as usize] = n;
            }
            TrKind::Num => {
                let n = match val.view() {
                    ValueView::Num(n) => n,
                    _ => return None,
                };
                self.trir.nl[frame.nbase as usize + p.slot as usize] = n.to_bits() as i64;
            }
            TrKind::Obj => {
                // Binding hllizes a raw `VMArray`/`VMHash` (ADR-12666) and a
                // `BOOTInt`/`BOOTNum`/`BOOTStr` box (#12881), as the general
                // binder does, before any check sees the value.
                let hll;
                let val = if val.needs_hllize_for_binding() {
                    hll = val.clone().hllize_for_binding();
                    &hll
                } else {
                    val
                };
                if p.type_name == "str" && !val.is_str_value() {
                    return None;
                }
                // A Proxy is FETCHed by the general binder; binding it here
                // would hand the body the Proxy itself (#18099).
                if val.is_proxy_value() {
                    return None;
                }
                // The doors look at the arguments as passed: a junction in a
                // variable shows only here, and the call autothreads over it.
                if val.is_junction_value() {
                    return None;
                }
                if p.implicit_any && !self.light_arg_is_any(val) {
                    return None;
                }
                if let Some(check) = &p.check {
                    if let Some(want) = check.defined
                        && crate::runtime::types::value_is_concrete(val) != want
                    {
                        return None;
                    }
                    if !base_known {
                        // The check runs in the caller's scope; a name that
                        // may mean another type there is the general binder's
                        // (#23111).
                        if self.type_spelling_is_ambiguous(&check.base) {
                            return None;
                        }
                        // A subset's `where` that throws leaves its exception
                        // in `err`, for the caller to raise rather than
                        // re-run the check on the general binder.
                        match self.type_matches_value_checked(&check.base, val) {
                            Ok(true) => {}
                            Ok(false) => return None,
                            Err(e) => {
                                *err = Some(e);
                                return None;
                            }
                        }
                    }
                }
                // Leaves have no item flag, and an object of the user type a
                // parameter names shows none but in its rendering: neither
                // pays for resolving the bind.
                let bound = if val.is_scalar_leaf()
                    || (p.bind == ScalarParamBind::Nominal && val.plain_instance_class().is_some())
                {
                    val.clone()
                } else {
                    let mode = match (p.bind, &p.check) {
                        (ScalarParamBind::Nominal, Some(check))
                            if self.user_type_skips_item_wrap(&check.base) =>
                        {
                            ScalarParamBind::Decont
                        }
                        (mode, _) => mode,
                    };
                    apply_scalar_param_bind(mode, val.clone())
                };
                self.trir.ol[frame.obase as usize + p.slot as usize] = bound;
            }
        }
        Some(())
    }

    /// Read a native `is rw` parameter out of the caller's slot, and settle
    /// where its result goes back.
    ///
    /// A slot the caller also mirrors by name (`needs_env_sync`), or that an
    /// inner closure captured, is resolved or promoted to a shared
    /// `ContainerRef` cell — the same promotion the untyped `is rw` path
    /// performs — after which both halves are the same container and the
    /// writeback is one store through it.
    fn bind_rw_slot(
        &mut self,
        slot: u32,
        caller_code: &CompiledCode,
        kind: TrKind,
    ) -> Option<(i64, RwTarget)> {
        let idx = slot as usize;
        if idx >= caller_code.locals.len() || idx >= self.locals.len() {
            return None;
        }
        // A variable an inner closure captured has its authoritative
        // container in the ENV, not in the frame slot — `WrapVarRef` resolves
        // exactly this before handing a caller lexical to an `is rw`
        // parameter.
        if let Some(cell) = self.trir_captured_cell(caller_code, idx) {
            self.locals[idx] = cell;
        }
        if let ValueView::ContainerRef(cell) = self.locals[idx].view() {
            if holds_narrow_native(&cell) {
                return None;
            }
            let inner = cell.load();
            let raw = kind.unbox_native(&inner)?;
            return Some((raw, RwTarget::Cell(slot, kind)));
        }
        let raw = kind.unbox_native(&self.locals[idx])?;
        // ALWAYS promote, exactly as the untyped `is rw` path does. Writing
        // the slot in place instead looks equivalent and is not: a closure
        // that captured the same variable, or an env mirror the caller keeps,
        // holds a container this write would never reach. The promotion
        // happens once per variable; every later call takes the cell branch.
        let name = caller_code.locals[idx].clone();
        let inner = self.locals[idx].clone();
        let cell = self.capture_var_cell_boxing_type_objects(caller_code, &name, inner, Some(slot));
        if !cell.is_container_ref() {
            return None;
        }
        self.locals[idx] = cell.clone();
        // As the untyped binder does: the cell checks and wraps what is
        // stored in it from any frame.
        self.register_slot_cell_constraint(caller_code, Some(slot), &cell, &name);
        if matches!(cell.view(), ValueView::ContainerRef(c) if holds_narrow_native(&c)) {
            return None;
        }
        Some((raw, RwTarget::Cell(slot, kind)))
    }

    /// The shared container an inner closure captured this caller local
    /// into, when the slot itself does not already hold it.
    fn trir_captured_cell(&self, caller_code: &CompiledCode, idx: usize) -> Option<Value> {
        if self.locals[idx].is_container_ref() || caller_code.container_ref_capture_syms.is_empty()
        {
            return None;
        }
        let sym = *caller_code.locals_sym.get(idx)?;
        if !caller_code.container_ref_capture_syms.contains(&sym) {
            return None;
        }
        self.env()
            .get_sym(sym)
            .filter(|v| v.is_container_ref())
            .cloned()
    }

    /// The cold path of a `CallTrir` site: rebuild the argument shape the
    /// untyped call site would have produced (every plain lexical wrapped in
    /// a slotted `VarRef`, which is what `WrapVarRef` does) and dispatch by
    /// name.
    pub(crate) fn exec_call_trir_fallback(
        &mut self,
        site: &crate::trir::TrCallSite,
        caller_code: &CompiledCode,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        let args = self.trir_site_fallback_args(site, caller_code);
        let name = site.name.resolve();
        // Mirror `exec_call_func_op`'s save/restore. A statically linked
        // site's arguments are all plain lexicals, never literals, so the
        // mask this call publishes for multi-candidate selection is empty —
        // but it must be published, or the callee's dispatch would read the
        // CALLER's.
        //
        // The site was linked to a USER routine, so the name must resolve the
        // way the untyped `CallFunc` resolves a user sub that shadows a core
        // routine: user declarations first. `call_function` matches builtin
        // names before it ever consults the registry, so a `sub copy(...)`
        // whose bind declined here used to run the core `copy` (#9288).
        let call_site = crate::runtime::call_site::CallSite::with_static(
            crate::runtime::StaticCallSite::from_trir(
                site.static_arg_types,
                &site.static_var_types,
            ),
        );
        let (args, callsite_line) = self.sanitize_call_args_owned(args);
        // A value parameter binds what a `Proxy` reads, which can be a junction.
        let args = self.auto_fetch_proxy_args_for_callee(&name, args)?;
        // A variable that holds a junction threads the call, as `CallFunc` does.
        if args.iter().any(Value::passes_junction)
            && let Some(threaded) = self.maybe_autothread_func_call(
                caller_code,
                &name,
                &args,
                &None,
                compiled_fns,
                &call_site,
            )?
        {
            self.apply_pending_rw_writeback(caller_code);
            return Ok(threaded);
        }
        self.test_pending_callsite_line = callsite_line;
        self.vm_call_function_fallback(&name, &args, &call_site)
    }

    /// The arguments the untyped call site a `CallTrir` replaced would have
    /// pushed: every plain lexical wrapped in a slotted `VarRef`, which is
    /// what `WrapVarRef` does.
    pub(crate) fn trir_site_fallback_args(
        &self,
        site: &crate::trir::TrCallSite,
        caller_code: &CompiledCode,
    ) -> Vec<Value> {
        let mut args = Vec::with_capacity(site.arg_slots.len());
        for &slot in &site.arg_slots {
            let value = self
                .locals
                .get(slot as usize)
                .cloned()
                .unwrap_or(Value::NIL);
            let sym = caller_code
                .locals_sym
                .get(slot as usize)
                .copied()
                .unwrap_or_else(|| crate::sym!(""));
            args.push(Value::varref_slotted(sym, value, None, Some(slot)));
        }
        args
    }
}

/// A binding's current value: the contents of a shared container cell, or
/// the value itself.
///
/// A cell whose content is itself a cell is the chain a `:=` rebind leaves
/// behind, which is never a value anyone means to see: it is collapsed, as
/// `Value::with_deref` collapses it for the VM. Stopping at the first cell
/// handed a method call the inner cell, so `associative.list` in a TRIR body
/// listed the container as one item rather than the hash's pairs.
///
/// By reference rather than `Value::into_deref`, which takes the container by
/// value and so pays an atomic increment and a matching decrement just to
/// look inside it.
// Cost: O(c), c = length of the cell chain (1 for an ordinary cell).
#[inline]
pub(super) fn deref_cell(v: &Value) -> Value {
    let Some(cell) = v.as_container_ref() else {
        return v.clone();
    };
    let mut val = cell.load();
    while let Some(next) = val.as_container_ref().map(|c| c.load()) {
        val = next;
    }
    val
}

/// Whether `cell` is a variable of a native type narrower than the bank a
/// parameter is held in (`int8`, `num32`): every store into it wraps, which
/// the copy back from a spill does not.
// Cost: O(1).
fn holds_narrow_native(cell: &crate::gc::Gc<crate::value::ContainerCell>) -> bool {
    crate::value::lookup_cell_constraint_unless_trivial(cell).is_some_and(|c| {
        c.ty == "num32"
            || (!matches!(c.ty.as_str(), "int" | "int64" | "num" | "num64")
                && crate::runtime::native_types::is_native_int_type(&c.ty))
    })
}
