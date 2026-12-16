//! Loop kernels: method calls and accessor reads on carried objects, computed
//! inline (ADR-22416 D1, D3, D4, stage E1).
//!
//! A carried object is a local the region never writes that holds a plain
//! instance at entry (`SlotKind::Obj`). The region may use it only as the
//! receiver or an argument of a borrowed call shape (`BorrowCallShape`): the
//! `GetLocal`s of the operands, then the `CallMethodMut`. The entry resolves
//! each such call now, as the borrowed call would answer it
//! ([`Interpreter::loop_obj_inlines`]), into a short program over machine
//! `Int`s and `Num`s ([`ObjInline`]):
//!
//! * an `Accessor` site-cache entry becomes one read of the accessor lane's
//!   slot;
//! * a `Plan` entry whose plan holds a numeric method kernel becomes the
//!   kernel's own ops, each read resolved to a layout slot and each value
//!   kind fixed by reading it now.
//!
//! # Why the program answers what the call would
//!
//! The entry asks every question the borrowed call asks before it answers
//! (`method_site_ic_borrowing_entry`, `method_site_ic_plan_current`,
//! `method_site_ic_kernel_on`'s per-call checks, `try_method_kernel`'s
//! gates), on the very values the slots hold. Nothing the region runs can
//! change any of them: it writes no object slot (the typing pass declines a
//! store into one), runs no user code and moves no registry generation
//! (ADR-19288 D2). What another thread could change is re-checked by every
//! read ([`loop_obj_read`]): both registry generations and the spec gate
//! epoch the entry resolved under. Each read also re-checks what the call
//! re-checks per call (the layout, no undeclared attribute, the value's
//! kind), and bails otherwise, which reruns the iteration on the generic
//! path (ADR-19288 D5). The arithmetic is the method kernel's own: checked
//! `Int` `+ - *` and `** k`, IEEE `Num`, a mixed pair as `Num`, `.sqrt` as
//! `sqrt_real`.
//!
//! A kernel compiled for one set of programs runs only when the entry
//! resolves the same set again (`LoopKernelInfo::obj_inlines`).

use super::vm_accessor_lane::accessor_lane_slot_index;
use super::vm_loop_kernel_compile::LoopCtx;
use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_k::K;
use super::vm_method_kernel::KOp;
use super::vm_method_kernel_value::KV;
use super::vm_method_site_ic::MethodSiteIcAction;
use super::*;
use crate::opcode::kernel_slot::{InlineOp, ObjInline, SlotKind};

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, StackSlotData, StackSlotKind, Value as ClValue, types};

/// A read helper's answer: the value is in `out`.
const OBJ_READ_OK: u32 = 0;
/// A read helper's answer: the read declines, and the iteration bails.
const OBJ_READ_DECLINE: u32 = 1;

/// The registry generations and spec gate epoch the entry resolved the
/// inlined calls under, which every read re-checks.
#[derive(Debug, Clone, Copy, Default)]
pub(super) struct ObjGuard {
    pub(super) method_generation: u64,
    pub(super) write_generation: u64,
    pub(super) spec_epoch: u64,
}

impl Interpreter {
    /// The inlined programs for the borrowed call shapes at `sites` whose
    /// receiver is a carried object, with the guard they were resolved
    /// under. `None`: a call on a carried object that cannot be inlined, so
    /// the region declines.
    // Cost: O(s * k), s = sites, k = kernel ops; once per loop entry.
    pub(super) fn loop_obj_inlines(
        &mut self,
        code: &CompiledCode,
        sites: &[u32],
        carried: &[(u32, SlotKind)],
    ) -> Option<(Vec<ObjInline>, ObjGuard)> {
        // Read before the latches are asked (`crate::spec_gate`'s contract).
        let spec_epoch = crate::spec_gate::snapshot_epoch();
        let kind = |s: u32| carried.iter().find(|c| c.0 == s).map(|c| c.1);
        let mut out = Vec::new();
        for &ip in sites {
            let shape = code.borrow_call_site(ip as usize)?;
            let slots = shape.slots();
            if kind(slots[0]) != Some(SlotKind::Obj) {
                // Not an object call: the region types its ops one by one.
                continue;
            }
            for (k, &s) in slots.iter().enumerate() {
                if kind(s) != Some(SlotKind::Obj)
                    || slots[..k].contains(&s)
                    || !self.get_local_reads_plain_clone(code, s as usize)
                {
                    return None;
                }
            }
            out.push(self.obj_inline_for(code, shape)?);
        }
        let guard = ObjGuard {
            method_generation: self.registry().method_generation,
            write_generation: self.registry_write_generation(),
            spec_epoch,
        };
        Some((out, guard))
    }

    /// The program for the borrowed call `shape`, every operand a carried
    /// object: what its site-cache entry answers now.
    // Cost: O(k), k = kernel ops.
    fn obj_inline_for(
        &mut self,
        code: &CompiledCode,
        shape: &crate::opcode::BorrowCallShape,
    ) -> Option<ObjInline> {
        let slots = shape.slots();
        let (method, arity) = (shape.method, shape.arity());
        let operands: Vec<Value> = slots
            .iter()
            .map(|&s| self.locals[s as usize].clone())
            .collect();
        let receiver = &operands[0];
        let class_name = receiver.plain_instance_class()?;
        let method_generation = self.registry().method_generation;
        let call_ip = shape.call_ip as usize;
        let key = super::vm_method_site_ic::site_key(code, call_ip);
        let (action, write_generation) = self.method_site_ic_borrowing_entry(
            shape,
            key,
            class_name,
            (method, arity),
            method_generation,
        )?;
        let (ops, result) = match action {
            MethodSiteIcAction::Accessor(slot) => {
                if arity != 0 || self.has_any_wrap_chains() {
                    return None;
                }
                let (layout, entry) = match slot {
                    Some(slot) => slot,
                    None => self.accessor_lane_entry_of(method, receiver)?,
                };
                let num = self.obj_lane_kind(receiver, layout, entry)?;
                let read = InlineOp::Read {
                    slot: slots[0],
                    layout,
                    attr: accessor_lane_slot_index(entry) as u32,
                    num,
                };
                (vec![read], if num { SlotKind::Num } else { SlotKind::Int })
            }
            MethodSiteIcAction::Plan { arg_keys, plan } => {
                if !self.method_site_ic_plan_current(method, write_generation) {
                    return None;
                }
                let (kernel, body) = Self::method_site_ic_kernel_of(arity, &arg_keys, &plan)?;
                let (target, args) = operands.split_first()?;
                if !kernel.numeric
                    || kernel.disabled.load(std::sync::atomic::Ordering::Relaxed)
                    || !super::vm_method_kernel_run::kernels_on()
                    || self.any_routine_wrapped()
                    || !args
                        .iter()
                        .zip(arg_keys.iter())
                        .all(|(arg, key)| arg.plain_instance_class() == Some(*key))
                {
                    return None;
                }
                let crate::value::InstancePeek { attributes, .. } = target.as_instance()?;
                if super::vm_method_call_attrs::CallAttrs::Cell(&attributes).has_alias_meta()
                    || !self.slot_frame_entry_ok(&plan.slot_atomic_names)
                    || !self.lean_args_ok(&plan.def, args)
                {
                    return None;
                }
                self.obj_kernel_program(&kernel.ops, body, slots, &operands)?
            }
            MethodSiteIcAction::Unplanned | MethodSiteIcAction::ProxyVar => return None,
        };
        Some(ObjInline {
            ip: shape.ip,
            call_ip: shape.call_ip,
            ops: ops.into_boxed_slice(),
            result,
        })
    }

    /// A numeric method kernel's `ops` as an inline program on the operand
    /// `slots` (receiver first) holding `operands`, with each read resolved
    /// to a layout slot and its kind read now. `None`: an op the program
    /// does not take, or a read that would not answer a number now.
    // Cost: O(k), k = kernel ops.
    fn obj_kernel_program(
        &mut self,
        kops: &[KOp],
        body: &CompiledCode,
        slots: &[u32],
        operands: &[Value],
    ) -> Option<(Vec<InlineOp>, SlotKind)> {
        let mut ops = Vec::with_capacity(kops.len());
        let mut stack: Vec<SlotKind> = Vec::new();
        let num_kind = |num: bool| if num { SlotKind::Num } else { SlotKind::Int };
        for kop in kops {
            let op = match *kop {
                KOp::Int(v) => {
                    stack.push(SlotKind::Int);
                    InlineOp::Int(v)
                }
                KOp::Num(f) => {
                    stack.push(SlotKind::Num);
                    InlineOp::Num(f)
                }
                KOp::Attr(idx) => {
                    let (layout, slot) = body
                        .attr_sites
                        .cached(body.attr_site_words(), idx as usize)?;
                    let num = obj_attr_kind(&operands[0], layout, slot)?;
                    stack.push(num_kind(num));
                    InlineOp::Read {
                        slot: slots[0],
                        layout,
                        attr: slot as u32,
                        num,
                    }
                }
                KOp::ParamAccessor(i, name, _) => {
                    let k = 1 + usize::from(i);
                    let (target, slot) = (operands.get(k)?, *slots.get(k)?);
                    let (layout, entry) = self.accessor_lane_entry_of(name, target)?;
                    let num = self.obj_lane_kind(target, layout, entry)?;
                    stack.push(num_kind(num));
                    InlineOp::Read {
                        slot,
                        layout,
                        attr: accessor_lane_slot_index(entry) as u32,
                        num,
                    }
                }
                // Only a generated accessor of the receiver; a call of another
                // leaf method stays with the method kernel.
                KOp::SelfMethod(name, _) => {
                    let (layout, entry) = self.accessor_lane_entry_of(name, &operands[0])?;
                    let num = self.obj_lane_kind(&operands[0], layout, entry)?;
                    stack.push(num_kind(num));
                    InlineOp::Read {
                        slot: slots[0],
                        layout,
                        attr: accessor_lane_slot_index(entry) as u32,
                        num,
                    }
                }
                KOp::Add | KOp::Sub | KOp::Mul => {
                    let (y, x) = (stack.pop()?, stack.pop()?);
                    stack.push(if (x, y) == (SlotKind::Int, SlotKind::Int) {
                        SlotKind::Int
                    } else {
                        SlotKind::Num
                    });
                    match kop {
                        KOp::Add => InlineOp::Add,
                        KOp::Sub => InlineOp::Sub,
                        _ => InlineOp::Mul,
                    }
                }
                // `num_pow_const`: an `Int` base only (a `Num` base always
                // bails the method kernel, so the region declines).
                KOp::PowConst(k) => {
                    if *stack.last()? != SlotKind::Int {
                        return None;
                    }
                    InlineOp::Pow(u32::try_from(k).ok()?)
                }
                KOp::Sqrt => {
                    stack.pop()?;
                    stack.push(SlotKind::Num);
                    InlineOp::Sqrt
                }
                KOp::Negate => {
                    stack.last()?;
                    InlineOp::Negate
                }
                _ => return None,
            };
            ops.push(op);
        }
        let result = stack.pop()?;
        stack.is_empty().then_some((ops, result))
    }

    /// Whether the accessor lane entry `entry` of `layout` reads a `Num`
    /// (`Some(true)`) or an `Int` (`Some(false)`) from `target` now.
    // Cost: O(1).
    fn obj_lane_kind(&self, target: &Value, layout: u32, entry: u32) -> Option<bool> {
        // The read helper takes the lane's slot as an attribute read: for an
        // `Int` or `Num` (the only kinds admitted) the lane answers the same
        // value, and the attribute read skips its aggregate handling.
        obj_attr_kind(target, layout, accessor_lane_slot_index(entry))
    }

    /// Whether the region may skip the exit bookkeeping of the calls it
    /// inlines: each list or candidate such a call clears is empty already,
    /// so clearing it after each call would change nothing.
    // Cost: O(1).
    pub(super) fn loop_obj_entry_ok(&mut self) -> bool {
        self.caches.ctor_lane_candidate = None;
        self.caches.plain_method_lane_candidate = None;
        self.pending_call_arg_sources().is_none()
            && self.dispatch.call_arg_source_slots.is_empty()
            && self.coherence.pending_rw_writeback_sources.is_empty()
            && self.coherence.pending_caller_var_writeback.is_empty()
            && self.coherence.pending_local_updates.is_empty()
    }
}

/// `Some(true)` for a `Num`, `Some(false)` for an `Int`, `None` otherwise.
// Cost: O(1).
fn kv_kind(v: &KV) -> Option<bool> {
    match v {
        KV::I(_) => Some(false),
        KV::F(_) => Some(true),
        _ => None,
    }
}

/// The value the method kernel's `Attr` read gives for layout slot `slot` of
/// `receiver`, whose layout must be `layout` (`kernel_attr_read`).
// Cost: O(1), one slot read under the instance's read guard.
fn obj_attr_value(receiver: &Value, layout: u32, slot: usize) -> Option<KV> {
    let ValueView::Instance { attributes, .. } = receiver.view() else {
        return None;
    };
    attributes.peek(|map| {
        if map.layout()?.id() != layout || map.has_undeclared() {
            return None;
        }
        KV::of(map.slot_vivify(slot)?)
    })
}

/// [`obj_attr_value`]'s kind, as [`kv_kind`].
// Cost: O(1).
fn obj_attr_kind(receiver: &Value, layout: u32, slot: usize) -> Option<bool> {
    kv_kind(&obj_attr_value(receiver, layout, slot)?)
}

/// The read helper of an inlined call: the attribute `a` names (the layout in
/// the high 32 bits, the layout slot in the low) of the carried
/// object in local `slot`, read as the call reads it, into `out` as an `i64`
/// or `f64` word. `b` is 1 for a `Num`, 0 for an `Int`. Declines
/// when a generation or the spec gate epoch moved since the entry, or the
/// value is not of the kind the kernel was compiled for.
///
/// # Safety
/// `interp` is the live interpreter and `ctx` the loop context the kernel
/// entry passed in; `out` is an 8-byte stack slot of the kernel.
pub(super) unsafe extern "C" fn loop_obj_read(
    interp: *mut Interpreter,
    ctx: *const LoopCtx,
    slot: u32,
    a: i64,
    b: i64,
    out: *mut u64,
) -> u32 {
    // SAFETY: see the function's safety contract. The interpreter is only
    // read here, and nothing else uses it during the native run.
    let (interp, guard) = unsafe { (&*interp, (*ctx).obj_guard) };
    if interp.registry().method_generation != guard.method_generation
        || interp.registry_write_generation() != guard.write_generation
        || crate::spec_gate::epoch() != guard.spec_epoch
    {
        return OBJ_READ_DECLINE;
    }
    let Some(target) = interp.locals.get(slot as usize) else {
        return OBJ_READ_DECLINE;
    };
    let (layout, index) = ((a as u64 >> 32) as u32, a as u32);
    let word = match (obj_attr_value(target, layout, index as usize), b != 0) {
        (Some(KV::I(v)), false) => v as u64,
        (Some(KV::F(f)), true) => f.to_bits(),
        _ => return OBJ_READ_DECLINE,
    };
    // SAFETY: `out` is the kernel's 8-byte stack slot (contract above).
    unsafe { *out = word };
    OBJ_READ_OK
}

impl Em<'_, '_> {
    /// Emit `inline`'s program: its value and kind.
    // Cost: O(k) instructions, k = program ops.
    pub(super) fn obj_inline(&mut self, inline: &ObjInline) -> Option<(ClValue, K)> {
        let mut stack: Vec<(ClValue, K)> = Vec::new();
        for op in inline.ops.iter() {
            match *op {
                InlineOp::Int(v) => {
                    let c = self.b.ins().iconst(types::I64, v);
                    stack.push((c, K::Int));
                }
                InlineOp::Num(f) => {
                    let c = self.b.ins().f64const(f);
                    stack.push((c, K::Num));
                }
                InlineOp::Read {
                    slot,
                    layout,
                    attr,
                    num,
                } => stack.push(self.obj_read(slot, layout, attr, num)),
                InlineOp::Add | InlineOp::Sub | InlineOp::Mul => {
                    let (y, ky) = stack.pop()?;
                    let (x, kx) = stack.pop()?;
                    stack.push(self.arith(*op, (x, kx), (y, ky)));
                }
                InlineOp::Pow(k) => {
                    let (x, _) = stack.pop()?;
                    let r = self.int_pow_const(x, k);
                    stack.push((r, K::Int));
                }
                InlineOp::Sqrt => {
                    let (x, k) = stack.pop()?;
                    let x = self.as_f64(x, k);
                    let r = self.b.ins().sqrt(x);
                    stack.push((r, K::Num));
                }
                InlineOp::Negate => {
                    let (x, k) = stack.pop()?;
                    let r = if k == K::Int {
                        let zero = self.b.ins().iconst(types::I64, 0);
                        let (r, of) = self.b.ins().ssub_overflow(zero, x);
                        let ok = self.b.ins().icmp_imm_s(IntCC::Equal, of, 0);
                        self.guard(ok);
                        r
                    } else {
                        self.b.ins().fneg(x)
                    };
                    stack.push((r, k));
                }
            }
        }
        let top = stack.pop()?;
        stack.is_empty().then_some(top)
    }

    /// `x op y` as the method kernel's `num_arith` computes it.
    // Cost: O(1).
    fn arith(
        &mut self,
        op: InlineOp,
        (x, kx): (ClValue, K),
        (y, ky): (ClValue, K),
    ) -> (ClValue, K) {
        if kx == K::Int && ky == K::Int {
            let (r, of) = match op {
                InlineOp::Add => self.b.ins().sadd_overflow(x, y),
                InlineOp::Sub => self.b.ins().ssub_overflow(x, y),
                _ => self.b.ins().smul_overflow(x, y),
            };
            let ok = self.b.ins().icmp_imm_s(IntCC::Equal, of, 0);
            self.guard(ok);
            (r, K::Int)
        } else {
            let x = self.as_f64(x, kx);
            let y = self.as_f64(y, ky);
            let r = match op {
                InlineOp::Add => self.b.ins().fadd(x, y),
                InlineOp::Sub => self.b.ins().fsub(x, y),
                _ => self.b.ins().fmul(x, y),
            };
            (r, K::Num)
        }
    }

    /// One attribute read through [`loop_obj_read`]; a decline bails.
    // Cost: O(1) instructions.
    fn obj_read(&mut self, slot: u32, layout: u32, attr: u32, num: bool) -> (ClValue, K) {
        let a = (u64::from(layout) << 32 | u64::from(attr)) as i64;
        let b = i64::from(num);
        let out =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
        let (interp, _) = self.elem_ptrs();
        let slot_v = self.b.ins().iconst(types::I32, i64::from(slot));
        let a = self.b.ins().iconst(types::I64, a);
        let b = self.b.ins().iconst(types::I64, b);
        let f = self
            .b
            .ins()
            .iconst(self.ptr, loop_obj_read as *const () as usize as i64);
        let call = self.b.ins().call_indirect(
            self.elem.read2,
            f,
            &[interp, self.ctxp, slot_v, a, b, out_addr],
        );
        let status = self.b.inst_results(call)[0];
        let ok = self
            .b
            .ins()
            .icmp_imm_s(IntCC::Equal, status, i64::from(OBJ_READ_OK));
        self.guard(ok);
        let (ty, k) = if num {
            (types::F64, K::Num)
        } else {
            (types::I64, K::Int)
        };
        (self.b.ins().stack_load(self.ptr, ty, out, 0), k)
    }
}
