//! Loop kernels: the end-of-iteration commit of buffered native attribute
//! writes (ADR-9291 Amendment 1, §A1.3, stage K2): the helpers the commit
//! calls and its emission. The writes themselves are typed and buffered in
//! `vm_loop_kernel_nqp_write`.

use super::vm_loop_kernel_nqp_write::{with_object, write_target_ok};
use super::vm_loop_kernel_obj::{OBJ_READ_DECLINE, OBJ_READ_OK, obj_guard_holds};
use super::vm_loop_kernel_types::LoopShape;
use super::*;
use crate::opcode::kernel_slot::{ObjPrograms, ObjWrite};

/// The commit's check of one buffered write: `b` is 1 for a `Num`, 0 for an
/// `Int`, plus 2 when the write's flag is set (an unflagged write checks
/// nothing). Declines when a guard moved or the target is no longer the
/// shape the write was resolved for (`write_target_ok`).
///
/// # Safety
/// `interp` is the live interpreter and `ctx` the loop context the kernel
/// entry passed in.
pub(super) unsafe extern "C" fn loop_obj_write_check(
    interp: *mut Interpreter,
    ctx: *const super::vm_loop_kernel_compile::LoopCtx,
    slot: u32,
    a: i64,
    b: i64,
    _out: *mut u64,
) -> u32 {
    if b & 2 == 0 {
        return OBJ_READ_OK;
    }
    // SAFETY: see the function's safety contract; the interpreter is only
    // read here.
    let (interp, guard) = unsafe { (&*interp, (*ctx).obj_guard) };
    if !obj_guard_holds(interp, guard) {
        return OBJ_READ_DECLINE;
    }
    let Some(held) = interp.locals.get(slot as usize) else {
        return OBJ_READ_DECLINE;
    };
    let (layout, attr) = ((a as u64 >> 32) as u32, a as u32 as usize);
    match with_object(held, |obj| write_target_ok(obj, layout, attr, b & 1 != 0)) {
        Some(()) => OBJ_READ_OK,
        None => OBJ_READ_DECLINE,
    }
}

/// The commit's write of one buffered value (`*out`, an `i64` or `f64`
/// word), after every flagged write passed [`loop_obj_write_check`]: the
/// op's own store into the slot (`InstanceAttrs::store_native_slot`, which
/// cannot refuse a target that just passed the check, as no code ran since).
/// Writes nothing for an unflagged write.
///
/// # Safety
/// As [`loop_obj_write_check`]; `out` points at the buffered word.
pub(super) unsafe extern "C" fn loop_obj_write(
    interp: *mut Interpreter,
    _ctx: *const super::vm_loop_kernel_compile::LoopCtx,
    slot: u32,
    a: i64,
    b: i64,
    out: *mut u64,
) -> u32 {
    if b & 2 == 0 {
        return OBJ_READ_OK;
    }
    // SAFETY: see the function's safety contract.
    let (interp, word) = unsafe { (&*interp, *out) };
    match store_word(interp, slot, a, b, word) {
        Some(()) => OBJ_READ_OK,
        None => OBJ_READ_DECLINE,
    }
}

/// The commit of a region's only write: [`loop_obj_write_check`]'s guard
/// check and the store in one call. The store re-checks the target under its
/// write lock and writes nothing when it declines, so the iteration still
/// bails before its first write.
///
/// # Safety
/// As [`loop_obj_write`].
pub(super) unsafe extern "C" fn loop_obj_write_one(
    interp: *mut Interpreter,
    ctx: *const super::vm_loop_kernel_compile::LoopCtx,
    slot: u32,
    a: i64,
    b: i64,
    out: *mut u64,
) -> u32 {
    if b & 2 == 0 {
        return OBJ_READ_OK;
    }
    // SAFETY: see the function's safety contract.
    let (interp, guard, word) = unsafe { (&*interp, (*ctx).obj_guard, *out) };
    if !obj_guard_holds(interp, guard) {
        return OBJ_READ_DECLINE;
    }
    match store_word(interp, slot, a, b, word) {
        Some(()) => OBJ_READ_OK,
        None => OBJ_READ_DECLINE,
    }
}

/// Store the buffered `word` into the attribute `a` names of the object the
/// local `slot` holds; `None` when the target is not in the resolved shape
/// (nothing stored).
// Cost: O(1), one write lock.
fn store_word(interp: &Interpreter, slot: u32, a: i64, b: i64, word: u64) -> Option<()> {
    let num = b & 1 != 0;
    let value = if num {
        Value::num(f64::from_bits(word))
    } else {
        Value::int(word as i64)
    };
    let (layout, attr) = ((a as u64 >> 32) as u32, a as u32 as usize);
    let held = interp.locals.get(slot as usize)?;
    with_object(held, |obj| {
        if obj.plain_instance_class()? == crate::sym!("Match") || obj.is_lazy_match_value() {
            return None;
        }
        let ValueView::Instance { attributes, .. } = obj.view() else {
            return None;
        };
        attributes.store_native_slot(layout, attr, value, num).ok()
    })
}

impl super::vm_loop_kernel_emit::Em<'_, '_> {
    /// The iteration's commit (see the module docs): every flagged write's
    /// check, each able to bail, then every flagged write.
    // Cost: O(w) instructions, two helper calls per write.
    pub(super) fn nqp_commit(&mut self) {
        let hashes = self.nqp_hash_bufs.len();
        // Deferred writes only fold into the run's last values, after
        // every check of the iteration passed (see `defer_writes`).
        let deferred = !self.nqp_defer.is_empty();
        let attrs = if deferred { 0 } else { self.nqp_writes.len() };
        if attrs + hashes == 0 {
            self.nqp_defer_fold();
            self.nqp_writes_reset();
            return;
        }
        // One write: check and store in one call. More: check them all,
        // then store them all.
        let single = attrs + hashes == 1;
        let passes: &[bool] = if single { &[false] } else { &[true, false] };
        for &pass in passes {
            for k in 0..attrs {
                let w = self.objs.writes[k];
                let (var, flag) = self.nqp_writes[k];
                let a = (u64::from(w.layout) << 32 | u64::from(w.attr)) as i64;
                let a = self.b.ins().iconst(types::I64, a);
                let helper = if pass {
                    loop_obj_write_check as *const () as usize
                } else if single {
                    loop_obj_write_one as *const () as usize
                } else {
                    loop_obj_write as *const () as usize
                };
                self.commit_call(helper, w.slot, a, (var, flag), w.num, pass || single);
            }
            for k in 0..hashes {
                let (_, slot, kind) = self.t_hash.writes[k];
                let (kvar, vvar, flag) = self.nqp_hash_bufs[k];
                let key = self.b.use_var(kvar);
                // `nqp_hash_write` re-checks the hash itself, so it is also
                // the whole commit of a single write.
                let helper = if pass {
                    super::vm_loop_kernel_nqp_hash::nqp_hash_write_check as *const () as usize
                } else {
                    super::vm_loop_kernel_nqp_hash::nqp_hash_write as *const () as usize
                };
                let num = kind == crate::opcode::kernel_slot::SlotKind::Num;
                self.commit_call(helper, slot, key, (vvar, flag), num, pass || single);
            }
        }
        self.nqp_defer_fold();
        // The next iteration starts with an empty buffer.
        self.nqp_writes_reset();
        self.nqp_hash_reset();
    }

    /// Fold each flagged write of the iteration into its deferred value and
    /// flag (nothing when the kernel does not defer).
    // Cost: O(w) instructions.
    fn nqp_defer_fold(&mut self) {
        for k in 0..self.nqp_defer.len() {
            let (var, flag) = self.nqp_writes[k];
            let (cv, cf) = self.nqp_defer[k];
            let (v, f) = (self.b.use_var(var), self.b.use_var(flag));
            let (old_v, old_f) = (self.b.use_var(cv), self.b.use_var(cf));
            let nv = self.b.ins().select(f, v, old_v);
            let nf = self.b.ins().bor(f, old_f);
            self.b.def_var(cv, nv);
            self.b.def_var(cf, nf);
        }
    }

    /// One commit helper call for a buffered write: `a` its target operand,
    /// the value word in `var`, `b` = the kind bit plus the flag in bit 1.
    /// `checked` bails on a declining status.
    // Cost: O(1) instructions.
    fn commit_call(
        &mut self,
        helper: usize,
        slot: u32,
        a: cranelift_codegen::ir::Value,
        (var, flag): (Variable, Variable),
        num: bool,
        checked: bool,
    ) {
        let out =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let word = self.b.use_var(var);
        self.b.ins().stack_store(self.ptr, word, out, 0);
        let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
        let (interp, _) = self.elem_ptrs();
        let slot_v = self.b.ins().iconst(types::I32, i64::from(slot));
        let f = self.b.use_var(flag);
        let f2 = self.b.ins().ishl_imm_u(f, 1);
        let b = self.b.ins().iadd_imm_s(f2, i64::from(num));
        let fp = self.b.ins().iconst(self.ptr, helper as i64);
        let call = self.b.ins().call_indirect(
            self.elem.read2,
            fp,
            &[interp, self.ctxp, slot_v, a, b, out_addr],
        );
        if checked {
            let status = self.b.inst_results(call)[0];
            let ok = self
                .b
                .ins()
                .icmp_imm_s(IntCC::Equal, status, i64::from(OBJ_READ_OK));
            self.guard(ok);
        }
    }
}

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, StackSlotData, StackSlotKind, types};
use cranelift_frontend::Variable;

/// The buffer variables of `writes`: each write's value word and flag.
// Cost: O(w).
pub(super) fn declare_write_vars(
    b: &mut cranelift_frontend::FunctionBuilder<'_>,
    writes: &[ObjWrite],
) -> Vec<(Variable, Variable)> {
    declare_write_vars_n(b, writes.len())
}

/// `n` pairs of `I64` variables, each 0.
// Cost: O(n) instructions.
fn declare_write_vars_n(
    b: &mut cranelift_frontend::FunctionBuilder<'_>,
    n: usize,
) -> Vec<(Variable, Variable)> {
    (0..n)
        .map(|_| {
            let v = b.declare_var(types::I64);
            let f = b.declare_var(types::I64);
            let zero = b.ins().iconst(types::I64, 0);
            b.def_var(v, zero);
            b.def_var(f, zero);
            (v, f)
        })
        .collect()
}

/// The most attribute writes a kernel defers to the end of its run.
pub(super) const MAX_DEFERRED: usize = 4;

/// Whether the region's attribute writes can wait for the end of the run
/// (ADR-9291 §A1.3, deferred commit): nothing in the region can observe the
/// attributes between iterations. That holds when the region calls nothing
/// (no call op, no inlined method, no construction, no call on a virtual
/// object), reads no attribute (its only `NqpAttrC` ops are the writes),
/// and scalar-replaces no `nqp::create` object. The type registry, the
/// objects' layouts and the slots' kinds then cannot move while the kernel
/// runs, so the store the run's end makes is the one each iteration's commit
/// would have made last, and a bail stores the last completed iteration's
/// values, as the per-iteration commit leaves them.
// Cost: O(i), i = region ops (compile time).
pub(super) fn defer_writes(code: &CompiledCode, shape: &LoopShape, objs: &ObjPrograms) -> bool {
    if objs.writes.is_empty()
        || objs.writes.len() > MAX_DEFERRED
        || !objs.inlines.is_empty()
        || !objs.virts.is_empty()
        || !objs.calls.is_empty()
        || !objs.nqp_virts.is_empty()
    {
        return false;
    }
    let is_write = |i: usize| objs.writes.iter().any(|w| w.call_ip as usize == i);
    shape.segments().into_iter().all(|(start, end, _)| {
        (start..end).all(|i| match code.ops.get(i) {
            Some(OpCode::NqpAttrC(_)) => is_write(i),
            Some(
                OpCode::CallTrir { .. }
                | OpCode::CallDefined
                | OpCode::CallFunc { .. }
                | OpCode::CallFuncNamed { .. }
                | OpCode::CallMethod { .. }
                | OpCode::CallMethodMut { .. }
                | OpCode::CallMethodDynamic { .. }
                | OpCode::CallMethodDynamicMut { .. }
                | OpCode::CallOnValue { .. }
                | OpCode::CallOnCodeVar { .. },
            ) => false,
            Some(_) => true,
            None => false,
        })
    })
}

/// Each deferred write's last committed value word and its "written in this
/// run" flag, both 0 at the start of the run.
// Cost: O(w) instructions.
pub(super) fn declare_defer_vars(
    b: &mut cranelift_frontend::FunctionBuilder<'_>,
    n: usize,
) -> Vec<(Variable, Variable)> {
    declare_write_vars_n(b, n)
}

/// Store each deferred write's value word and flag at `DEFER_BASE` on: the
/// exit's and the bail's last stores (the bail's are the last completed
/// iteration's, since only a commit updates them).
// Cost: O(w) instructions.
pub(super) fn store_deferred(
    b: &mut cranelift_frontend::FunctionBuilder<'_>,
    defer: &[(Variable, Variable)],
    buf: cranelift_codegen::ir::Value,
) {
    let mf = cranelift_codegen::ir::MemFlagsData::trusted();
    for (k, &(v, f)) in defer.iter().enumerate() {
        let at = super::vm_loop_kernel::DEFER_BASE + 2 * k;
        let v = b.use_var(v);
        b.ins().store(mf, v, buf, 8 * at as i32);
        let f = b.use_var(f);
        b.ins().store(mf, f, buf, 8 * (at + 1) as i32);
    }
}

impl Interpreter {
    /// The run's deferred attribute writes (see [`defer_writes`]), from the
    /// words the kernel left at `DEFER_BASE`: each flagged one is stored
    /// through the commit's own store. A kernel that defers nothing leaves
    /// every flag 0.
    // Cost: O(w), one write lock per flagged write.
    pub(super) fn nqp_deferred_writeback(
        &mut self,
        code: &CompiledCode,
        objs: &ObjPrograms,
        buf: &[u64],
    ) -> Result<(), RuntimeError> {
        for (k, w) in objs.writes.iter().take(MAX_DEFERRED).enumerate() {
            let at = super::vm_loop_kernel::DEFER_BASE + 2 * k;
            let (Some(&word), Some(&flag)) = (buf.get(at), buf.get(at + 1)) else {
                break;
            };
            if flag == 0 {
                continue;
            }
            let a = (u64::from(w.layout) << 32 | u64::from(w.attr)) as i64;
            if store_word(self, w.slot, a, i64::from(w.num), word).is_some() {
                continue;
            }
            // Nothing ran that could move the target (`defer_writes`), so
            // this does not happen; if it did, the op's own store decides.
            let value = if w.num {
                Value::num(f64::from_bits(word))
            } else {
                Value::int(word as i64)
            };
            let (Some(OpCode::NqpAttrC(csite)), Some(held)) = (
                code.ops.get(w.call_ip as usize),
                self.locals.get(w.slot as usize),
            ) else {
                continue;
            };
            let obj = match held.view() {
                ValueView::ContainerRef(cell) => cell
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .clone(),
                _ => held.clone(),
            };
            crate::runtime::nqp_attr::nqp_bindattr_named("bindattr", &obj, csite.site.name, value)?;
        }
        Ok(())
    }
}
