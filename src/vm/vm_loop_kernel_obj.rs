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
use super::vm_method_kernel::KOp;
use super::vm_method_kernel_value::KV;
use super::vm_method_site_ic::MethodSiteIcAction;
use super::*;
use crate::opcode::kernel_slot::{InlineOp, ObjInline, ObjVirt, SlotKind};

/// A read helper's answer: the value is in `out`.
pub(super) const OBJ_READ_OK: u32 = 0;
/// A read helper's answer: the read declines, and the iteration bails.
pub(super) const OBJ_READ_DECLINE: u32 = 1;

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
    /// receiver is a carried object or a scalar-replaced one (`virts`).
    /// `None`: such a call that cannot be inlined, so the region declines.
    // Cost: O(s * k), s = sites, k = kernel ops; once per loop entry.
    pub(super) fn loop_obj_inlines(
        &mut self,
        code: &CompiledCode,
        sites: &[u32],
        carried: &[(u32, SlotKind)],
        virts: &[ObjVirt],
    ) -> Option<Vec<ObjInline>> {
        let is_obj = |s: u32| {
            carried.iter().any(|c| c.0 == s && c.1 == SlotKind::Obj)
                || virts.iter().any(|v| v.slot == s)
        };
        let mut out = Vec::new();
        for &ip in sites {
            // A construction, or a call on a virtual receiver (ADR-22539,
            // `vm_loop_kernel_call`).
            // An nqp attribute bind (ADR-9291 K2): `nqp_attr_writes`.
            if super::vm_loop_kernel_nqp_write::nqp_bind_site_conv(code, ip as usize).is_some()
                || super::vm_loop_kernel_nqp_virt::nqp_create_site(code, ip as usize).is_some()
            {
                continue;
            }
            // An nqp attribute read (ADR-9291 K1): a carried receiver only.
            if let Some((s, _)) = super::vm_loop_kernel_nqp_attr::nqp_obj_site(code, ip as usize) {
                if !carried.iter().any(|c| c.0 == s && c.1 == SlotKind::Obj) {
                    return None;
                }
                let inline = if super::vm_loop_kernel_nqp_attr::nqp_istype_site(code, ip as usize)
                    .is_some()
                {
                    self.nqp_istype_inline(code, ip as usize)?
                } else {
                    self.nqp_attr_inline(code, ip as usize)?
                };
                out.push(inline);
                continue;
            }
            if super::vm_loop_kernel_virt::ctor_site(code, ip as usize).is_some()
                || !code.borrow_call_sites().starts_at(ip as usize)
            {
                continue;
            }
            let shape = code.borrow_call_site(ip as usize)?;
            let slots = shape.slots();
            if !is_obj(slots[0]) {
                // Not an object call: the region types its ops one by one.
                continue;
            }
            for (k, &s) in slots.iter().enumerate() {
                if !is_obj(s)
                    || slots[..k].contains(&s)
                    || !self.get_local_reads_plain_clone(code, s as usize)
                {
                    return None;
                }
            }
            out.push(self.obj_inline_for(code, shape)?);
        }
        Some(out)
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
        let method_generation = self.types.registry().method_generation;
        let call_ip = shape.call_ip as usize;
        let key = super::vm_method_site_ic::site_key(code, call_ip);
        let (action, write_generation) = self.method_site_ic_borrowing_entry(
            shape,
            key,
            class_name,
            (method, arity),
            method_generation,
        )?;
        let (ops, result, strs) = match action {
            MethodSiteIcAction::Accessor(slot) => {
                if arity != 0 || self.types.method_wrapped_on(class_name, method) {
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
                let kind = if num { SlotKind::Num } else { SlotKind::Int };
                (vec![read], kind, Box::default())
            }
            MethodSiteIcAction::Plan { arg_keys, plan } => {
                if !self
                    .types
                    .method_site_ic_plan_current(class_name, method, write_generation)
                {
                    return None;
                }
                let (kernel, body) =
                    crate::runtime::Interpreter::method_site_ic_kernel_of(arity, &arg_keys, &plan)?;
                let (target, args) = operands.split_first()?;
                // A numeric kernel, or one that joins `Str`s (ADR-22513 D3),
                // whose result the program checks below.
                if !(kernel.numeric || kernel.concats)
                    || kernel.disabled.load(std::sync::atomic::Ordering::Relaxed)
                    || !super::vm_method_kernel_run::kernels_on()
                    || self.dispatch.compiled_bodies_miss_a_wrap()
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
                let (ops, result) = self.obj_kernel_program(&kernel.ops, body, slots, &operands)?;
                if !kernel.numeric && result != SlotKind::Str {
                    return None;
                }
                (ops, result, kernel.strs.clone())
            }
            MethodSiteIcAction::Unplanned | MethodSiteIcAction::ProxyVar => return None,
        };
        Some(ObjInline {
            ip: shape.ip,
            call_ip: shape.call_ip,
            ops: ops.into_boxed_slice(),
            result,
            strs,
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
                    // A plain `Str` is read into a `Str` lane (ADR-22513 D3).
                    if let Some(KV::S(v)) = obj_attr_value(&operands[0], layout, slot)
                        && v.is_str_value()
                    {
                        stack.push(SlotKind::Str);
                        ops.push(InlineOp::ReadStr {
                            slot: slots[0],
                            layout,
                            attr: slot as u32,
                        });
                        continue;
                    }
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
                    if x == SlotKind::Str || y == SlotKind::Str {
                        return None;
                    }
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
                    if stack.pop()? == SlotKind::Str {
                        return None;
                    }
                    stack.push(SlotKind::Num);
                    InlineOp::Sqrt
                }
                KOp::Negate => {
                    if !matches!(stack.last()?, SlotKind::Int | SlotKind::Num) {
                        return None;
                    }
                    InlineOp::Negate
                }
                KOp::Str(i) => {
                    stack.push(SlotKind::Str);
                    InlineOp::Str(u32::from(i))
                }
                // `~` of `Str`s and `Int`s, joined pairwise (a `Num` piece's
                // formatting stays with the generic path, ADR-22513 D2).
                KOp::ConcatN(n) => {
                    let n = usize::from(n);
                    let pieces = stack.split_off(stack.len().checked_sub(n)?);
                    if n < 2
                        || pieces
                            .iter()
                            .any(|k| !matches!(k, SlotKind::Str | SlotKind::Int))
                    {
                        return None;
                    }
                    stack.push(SlotKind::Str);
                    for _ in 2..n {
                        ops.push(InlineOp::Concat);
                    }
                    InlineOp::Concat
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
        self.dispatch.pending_call_arg_sources().is_none()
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
pub(super) fn obj_attr_value(receiver: &Value, layout: u32, slot: usize) -> Option<KV> {
    obj_attr_with(receiver, layout, slot, KV::of)
}

/// `f` of the value in layout slot `slot` of `receiver`, whose layout must
/// be `layout`, borrowed under the instance's read guard as the method
/// kernel's `Attr` read finds it (`kernel_attr_read`). `f` must not touch
/// the instance.
// Cost: O(1) plus `f`.
pub(super) fn obj_attr_with<R>(
    receiver: &Value,
    layout: u32,
    slot: usize,
    f: impl FnOnce(&Value) -> Option<R>,
) -> Option<R> {
    let ValueView::Instance { attributes, .. } = receiver.view() else {
        return None;
    };
    attributes.peek(|map| {
        if map.layout()?.id() != layout || map.has_undeclared() {
            return None;
        }
        f(map.slot_vivify(slot)?)
    })
}

/// [`obj_attr_value`]'s kind, as [`kv_kind`].
// Cost: O(1).
fn obj_attr_kind(receiver: &Value, layout: u32, slot: usize) -> Option<bool> {
    kv_kind(&obj_attr_value(receiver, layout, slot)?)
}

/// Whether the registry generations and the spec gate epoch are still the
/// ones the entry resolved the inlined calls under (`guard`).
// Cost: O(1).
pub(super) fn obj_guard_holds(interp: &Interpreter, guard: ObjGuard) -> bool {
    interp.types.registry().method_generation == guard.method_generation
        && interp.types.registry_write_generation() == guard.write_generation
        && crate::spec_gate::epoch() == guard.spec_epoch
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
    if !obj_guard_holds(interp, guard) {
        return OBJ_READ_DECLINE;
    }
    let Some(held) = interp.locals.get(slot as usize) else {
        return OBJ_READ_DECLINE;
    };
    // An nqp-bound object sits in an immutable binding cell (ADR-9291 K1):
    // read it under the cell's lock, without a clone.
    let (layout, index) = ((a as u64 >> 32) as u32, a as u32);
    let read = |target: &Value| match (obj_attr_value(target, layout, index as usize), b != 0) {
        (Some(KV::I(v)), false) => Some(v as u64),
        (Some(KV::F(f)), true) => Some(f.to_bits()),
        _ => None,
    };
    let word = match held.view() {
        ValueView::ContainerRef(cell) => {
            if cell.readonly_kind() != Some(crate::ast::ReadonlyKind::Immutable) {
                return OBJ_READ_DECLINE;
            }
            let inner = cell
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            read(&inner)
        }
        _ => read(held),
    };
    let Some(word) = word else {
        return OBJ_READ_DECLINE;
    };
    // SAFETY: `out` is the kernel's 8-byte stack slot (contract above).
    unsafe { *out = word };
    OBJ_READ_OK
}
