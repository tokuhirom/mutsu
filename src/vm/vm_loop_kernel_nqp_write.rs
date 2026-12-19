//! Loop kernels: `nqp::bindattr_i` / `nqp::bindattr_n` on a carried object
//! (ADR-9291 D7, stage K2), written through a per-iteration store buffer.
//!
//! The site is `GetLocal(obj) ... <value> ... NqpAttrC { Bind, conv Int|Num }`
//! with a folded bareword class operand. The typing pass types the receiver
//! read as `K::ObjRef(slot)`, which only the bind consumes. At entry each
//! bind site is resolved for every carried object it could store into: the
//! layout slot its bare key names, with the kind it holds now (`ObjWrite`).
//!
//! # Why a bail after a write is safe (ADR-9291 §A1.3)
//!
//! A bail reruns the whole iteration on the generic path from the state the
//! iteration began with. So the bind does not write when it runs: it puts
//! its value in its own buffer variable and sets its flag. After the
//! iteration's last op (and after the counter's overflow guard), the commit
//! first re-checks every flagged entry ([`loop_obj_write_check`]: the
//! registry generations and spec epoch, the receiver's layout, no undeclared
//! key, the slot's current kind) and bails if any fails; only then does it
//! write every flagged entry ([`loop_obj_write`]), which cannot fail. The
//! commit is the iteration's last bail point and bails before its first
//! write, so each write happens once: in the commit or in the rerun.
//!
//! The typing pass keeps the buffer exact: at most one bind per target in
//! the region, no read of a target after its bind in walk order (so a read
//! never needs the buffer), and binds only in the kernel's own body (not in
//! a nested loop, which would run one several times per iteration).
//!
//! The write is the op's own store (`bind_attr_through`, as
//! `nqp_bindattr_named` does for a plain instance and an `Int` / `Num`),
//! and it never changes the slot's kind, so an inlined read typed for that
//! kind still answers what the generic read would.

use super::vm_loop_kernel_k::K;
use super::vm_loop_kernel_nqp_attr::nqp_receiver;
use super::vm_loop_kernel_obj::{OBJ_READ_DECLINE, OBJ_READ_OK, obj_guard_holds};
use super::vm_loop_kernel_typing::Walk;
use super::*;
use crate::opcode::kernel_slot::{InlineOp, ObjWrite, SlotKind};
use crate::opcode_sites::{NqpAttrConv, NqpAttrSiteKind};

/// Whether the op at `i` is a native attribute bind the kernel takes, and
/// whether it binds a `Num`.
// Cost: O(1).
pub(super) fn nqp_attr_bind_site(code: &CompiledCode, i: usize) -> Option<bool> {
    let OpCode::NqpAttrC(csite) = code.ops.get(i)? else {
        return None;
    };
    let site = csite.site;
    (site.kind == NqpAttrSiteKind::Bind
        && matches!(site.conv, NqpAttrConv::Int | NqpAttrConv::Num)
        && csite.class.as_ref().is_some_and(|c| c.effect_only)
        && !site.name.code_do
        && !site.name.container_storage
        && site
            .name
            .write_key
            .is_some_and(|k| !crate::sym_in!(k, "hash" | "list")))
    .then_some(site.conv == NqpAttrConv::Num)
}

/// The instance a carried local holds, as `f` sees it: the value itself, or
/// the one an immutable binding cell around it holds (`$c := <object>`).
// Cost: O(1) plus `f`; one lock for a binding cell.
fn with_object<R>(held: &Value, f: impl FnOnce(&Value) -> Option<R>) -> Option<R> {
    match held.view() {
        ValueView::ContainerRef(cell) => {
            if cell.readonly_kind() != Some(crate::ast::ReadonlyKind::Immutable) {
                return None;
            }
            let inner = cell
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            f(&inner)
        }
        _ => f(held),
    }
}

/// Whether `obj` is a plain instance laid out by `layout` with no undeclared
/// key whose slot `attr` holds an `Int` (or a `Num` when `num`): the shape
/// in which the op's store is a store of that slot keeping its kind.
// Cost: O(1).
fn write_target_ok(obj: &Value, layout: u32, attr: usize, num: bool) -> Option<()> {
    if obj.plain_instance_class()? == crate::sym!("Match") || obj.is_lazy_match_value() {
        return None;
    }
    let ValueView::Instance { attributes, .. } = obj.view() else {
        return None;
    };
    attributes.peek(|map| {
        let l = map.layout()?;
        if l.id() != layout || map.has_undeclared() {
            return None;
        }
        match map.slot_vivify(attr)?.view() {
            ValueView::Int(_) if !num => Some(()),
            ValueView::Num(_) if num => Some(()),
            _ => None,
        }
    })
}

impl Interpreter {
    /// Each bind site in `sites`, resolved for every carried object it could
    /// store into now. `None` declines the region: a site that no carried
    /// object answers, or a written object another carried slot also holds.
    // Cost: O((s + w) * c), s = sites, w = writes, c = carried objects; once
    // per loop entry.
    pub(super) fn nqp_attr_writes(
        &self,
        code: &CompiledCode,
        sites: &[u32],
        carried: &[(u32, SlotKind)],
    ) -> Option<Vec<ObjWrite>> {
        let generation = self.types.registry_write_generation();
        let mut out = Vec::new();
        for &ip in sites {
            let Some(num) = nqp_attr_bind_site(code, ip as usize) else {
                continue;
            };
            let OpCode::NqpAttrC(csite) = &code.ops[ip as usize] else {
                return None;
            };
            csite.class.as_ref()?.cached(generation)?;
            let key = csite.site.name.write_key?;
            let before = out.len();
            for &(slot, kind) in carried {
                if kind != SlotKind::Obj {
                    continue;
                }
                let Some(held) = self.get_local_fast_slot(code, slot as usize) else {
                    continue;
                };
                let found = with_object(held, |obj| {
                    let ValueView::Instance { attributes, .. } = obj.view() else {
                        return None;
                    };
                    let (layout, attr) = attributes
                        .peek(|map| Some((map.layout()?.id(), map.layout()?.slot_of(key)?)))?;
                    write_target_ok(obj, layout, attr, num)?;
                    Some((layout, attr))
                });
                if let Some((layout, attr)) = found {
                    out.push(ObjWrite {
                        call_ip: ip,
                        slot,
                        layout,
                        attr: u32::try_from(attr).ok()?,
                        num,
                    });
                }
            }
            if out.len() == before {
                return None;
            }
        }
        // A read through another name of a written object would miss the
        // buffered value (the typing pass orders reads and binds per slot):
        // each written object is held by one carried slot only.
        let id_of = |slot: u32| {
            let held = self.get_local_fast_slot(code, slot as usize)?;
            with_object(held, |obj| match obj.view() {
                ValueView::Instance { id, .. } => Some(id),
                _ => None,
            })
        };
        for w in &out {
            let id = id_of(w.slot)?;
            for &(slot, kind) in carried {
                if kind == SlotKind::Obj && slot != w.slot && id_of(slot) == Some(id) {
                    return None;
                }
            }
        }
        Some(out)
    }
}

impl Walk<'_> {
    /// Type a bind's receiver read or the bind at `i` (see the module docs):
    /// the ip after it, or `Some(None)` when `i` is neither. `None` declines.
    // Cost: O(w), w = resolved writes.
    pub(super) fn nqp_write_step(&mut self, i: usize, stack: &mut Vec<K>) -> Option<Option<usize>> {
        let objs = self.objs;
        if objs.writes.is_empty() {
            return Some(None);
        }
        match self.code.ops.get(i)? {
            // The receiver of a bind; a `GetLocal` that starts an inlined
            // read stays the read's (`obj_step`).
            OpCode::GetLocal(s)
                if objs.writes.iter().any(|w| w.slot == *s)
                    && !objs.inlines.iter().any(|o| o.ip as usize == i) =>
            {
                stack.push(K::ObjRef(*s));
                Some(Some(nqp_receiver(self.code, i)?.1))
            }
            OpCode::NqpAttrC(_) => {
                let Some(num) = nqp_attr_bind_site(self.code, i) else {
                    return Some(None);
                };
                let value = stack.pop()?;
                let K::ObjRef(slot) = stack.pop()? else {
                    return None;
                };
                let w = objs
                    .writes
                    .iter()
                    .position(|w| w.call_ip as usize == i && w.slot == slot)?;
                let target = (slot, objs.writes[w].attr);
                // One bind per target, in the kernel's own body, of the kind
                // the slot holds.
                if self.depth != 0
                    || value != if num { K::Num } else { K::Int }
                    || self.t.nqp_written.iter().any(|&k| {
                        let o = objs.writes[k as usize];
                        (o.slot, o.attr) == target
                    })
                {
                    return None;
                }
                self.t.nqp_written.push(w as u32);
                stack.push(value);
                Some(Some(i + 1))
            }
            _ => Some(None),
        }
    }

    /// Whether the inlined read of `attr` of the object in `slot` comes
    /// before any bind of it in the iteration (a read never looks in the
    /// store buffer).
    // Cost: O(w), w = binds typed so far.
    pub(super) fn nqp_read_ok(&self, ops: &[InlineOp]) -> bool {
        ops.iter().all(|op| match *op {
            InlineOp::Read { slot, attr, .. } | InlineOp::ReadStr { slot, attr, .. } => {
                !self.t.nqp_written.iter().any(|&k| {
                    let o = self.objs.writes[k as usize];
                    (o.slot, o.attr) == (slot, attr)
                })
            }
            _ => true,
        })
    }
}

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
    /// Emit a bind's receiver read (a placeholder) or the bind at `i`, which
    /// buffers its value and sets its flag: the ip after it, or `Some(None)`
    /// when `i` is neither.
    // Cost: O(w) instructions, w = resolved writes.
    pub(super) fn nqp_write_emit(
        &mut self,
        i: usize,
        stack: &mut Vec<(ClValue, K)>,
    ) -> Option<Option<usize>> {
        if self.objs.writes.is_empty() {
            return Some(None);
        }
        match self.code.ops.get(i)? {
            OpCode::GetLocal(s)
                if self.objs.writes.iter().any(|w| w.slot == *s)
                    && !self.objs.inlines.iter().any(|o| o.ip as usize == i) =>
            {
                let placeholder = self.b.ins().iconst(types::I64, 0);
                stack.push((placeholder, K::ObjRef(*s)));
                Some(Some(nqp_receiver(self.code, i)?.1))
            }
            OpCode::NqpAttrC(_) if nqp_attr_bind_site(self.code, i).is_some() => {
                let (value, k) = stack.pop()?;
                let (_, K::ObjRef(slot)) = stack.pop()? else {
                    return None;
                };
                let w = self
                    .objs
                    .writes
                    .iter()
                    .position(|w| w.call_ip as usize == i && w.slot == slot)?;
                let (var, flag) = *self.nqp_writes.get(w)?;
                let bits = if k == K::Num {
                    self.b.ins().bitcast(
                        types::I64,
                        cranelift_codegen::ir::MemFlagsData::new(),
                        value,
                    )
                } else {
                    value
                };
                self.b.def_var(var, bits);
                let one = self.b.ins().iconst(types::I64, 1);
                self.b.def_var(flag, one);
                stack.push((value, k));
                Some(Some(i + 1))
            }
            _ => Some(None),
        }
    }

    /// Clear every write's flag: the start of an iteration.
    // Cost: O(w) instructions.
    pub(super) fn nqp_writes_reset(&mut self) {
        for k in 0..self.nqp_writes.len() {
            let zero = self.b.ins().iconst(types::I64, 0);
            self.b.def_var(self.nqp_writes[k].1, zero);
        }
    }

    /// The iteration's commit (see the module docs): every flagged write's
    /// check, each able to bail, then every flagged write.
    // Cost: O(w) instructions, two helper calls per write.
    pub(super) fn nqp_commit(&mut self) {
        if self.nqp_writes.is_empty() {
            return;
        }
        // One write: check and store in one call. More: check them all,
        // then store them all.
        let single = self.nqp_writes.len() == 1;
        let passes: &[bool] = if single { &[false] } else { &[true, false] };
        for &pass in passes {
            for k in 0..self.nqp_writes.len() {
                let w = self.objs.writes[k];
                let (var, flag) = self.nqp_writes[k];
                let out = self.b.create_sized_stack_slot(StackSlotData::new(
                    StackSlotKind::ExplicitSlot,
                    8,
                    3,
                ));
                let word = self.b.use_var(var);
                self.b.ins().stack_store(self.ptr, word, out, 0);
                let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
                let (interp, _) = self.elem_ptrs();
                let slot_v = self.b.ins().iconst(types::I32, i64::from(w.slot));
                let a = (u64::from(w.layout) << 32 | u64::from(w.attr)) as i64;
                let a = self.b.ins().iconst(types::I64, a);
                // `b`: bit 0 the kind, bit 1 the flag.
                let f = self.b.use_var(flag);
                let f2 = self.b.ins().ishl_imm_u(f, 1);
                let b = self.b.ins().iadd_imm_s(f2, i64::from(w.num));
                let helper = if pass {
                    loop_obj_write_check as *const () as usize
                } else if single {
                    loop_obj_write_one as *const () as usize
                } else {
                    loop_obj_write as *const () as usize
                };
                let fp = self.b.ins().iconst(self.ptr, helper as i64);
                let call = self.b.ins().call_indirect(
                    self.elem.read2,
                    fp,
                    &[interp, self.ctxp, slot_v, a, b, out_addr],
                );
                if pass || single {
                    let status = self.b.inst_results(call)[0];
                    let ok = self
                        .b
                        .ins()
                        .icmp_imm_s(IntCC::Equal, status, i64::from(OBJ_READ_OK));
                    self.guard(ok);
                }
            }
        }
        // The next iteration starts with an empty buffer.
        self.nqp_writes_reset();
    }
}

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, StackSlotData, StackSlotKind, Value as ClValue, types};
use cranelift_frontend::Variable;

/// The buffer variables of `writes`: each write's value word and flag.
// Cost: O(w).
pub(super) fn declare_write_vars(
    b: &mut cranelift_frontend::FunctionBuilder<'_>,
    writes: &[ObjWrite],
) -> Vec<(Variable, Variable)> {
    writes
        .iter()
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
