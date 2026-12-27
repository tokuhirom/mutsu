//! Loop kernels: value slots (ADR-9291 Amendment 3, D9 and D10, stages K6
//! and K7).
//!
//! A carried scalar the region only stores into, each store the result of an
//! object-valued nqp op (`$t = nqp::hash()`, `$t = nqp::atkey($h, 'k')`,
//! `$t = nqp::create(C)`, `$t = nqp::getattr($o, C, '$!a')`), is
//! a *value slot* (`SlotKind::Val`), whatever it holds. Only its last stored
//! value matters and nothing in the region reads it, so the kernel keeps
//! that value in one of the run's lanes (`vm_kernel_strv::StrLanes`, which
//! hold any `Value`): a store replaces the lane's value, the iteration's
//! header makes it the iteration's start value, the exit stores the lane
//! through the ordinary store once, and a bail stores the start value of the
//! bailed iteration (`strv_writeback`), so the generic rerun begins from
//! what the last finished iteration left (ADR-19288 D5).
//!
//! # What makes a slot a value slot
//!
//! - `carried_slots` sees every op of the region; a slot qualifies when each
//!   op naming it is a store of a [`val_unit`] (the producer, its readonly
//!   check, the `SetLocal`). No closure, `\$t`, `.VAR`, var-ref or call
//!   argument names the slot then, since each of those is an op that names
//!   it. A region with a call keeps none (a callee could reach it by name).
//! - The entry ([`Interpreter::val_slot_ok`]) checks the slot itself: untyped,
//!   no name-based reader, not `state` / `our`, no container or Proxy in the
//!   slot or under its name in env (a container's `STORE` would see every
//!   store the kernel skips), and the lean store's metadata latches clear.
//!
//! # Exits
//!
//! A kernel region has no `last` / `return` / `die` op of its own and a
//! producer declines instead of raising, so the run ends only at the loop's
//! exit or at a bail; both go through the write-back.

use super::vm_kernel_elem::{KERNEL_ELEM_DECLINE, KERNEL_ELEM_OK};
use super::vm_loop_kernel_compile::LoopCtx;
use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_types::K;
use super::vm_loop_kernel_typing::Walk;
use super::*;
use crate::opcode::kernel_slot::SlotKind;

use cranelift_codegen::ir::{InstBuilder, StackSlotData, StackSlotKind, types};

/// Whether kernels take the nqp object, hash and bind ops of ADR-9291 D7-D9
/// (`MUTSU_KERNEL_NQP_OBJ=off` says no: a region holding one declines).
pub(super) fn nqp_obj_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_KERNEL_NQP_OBJ").as_deref() != Ok("off"))
}

/// An object-valued nqp op whose result a value slot takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ValProducer {
    /// `nqp::hash()`: a fresh, empty storage.
    Hash = 0,
    /// `nqp::atkey($h, 'k')` on a carried `nqp::hash()` (ADR-9291 K4).
    AtKey = 1,
    /// `nqp::create(C)` of a bareword class that makes a plain instance.
    Create = 2,
    /// `nqp::getattr($r, C, '$!a')` with a constant class operand, on a
    /// local `$r` the region names nowhere else.
    GetAttr = 3,
}

/// A value-slot store starting at op `i`: its producer, the slot it stores
/// into, the ops it spans and, for `GetAttr`, the receiver's local. The
/// shapes are `<producer>; CheckReadOnly; SetLocal(slot)` for the first
/// three (an `atkey`'s operands are typed on their own, ADR-9291 K4) and
/// `GetLocal(r); LoadConst(class); NqpAttrC; CheckReadOnly; SetLocal(slot)`
/// for `GetAttr`.
#[derive(Debug, Clone, Copy)]
pub(super) struct ValUnit {
    pub(super) producer: ValProducer,
    pub(super) slot: u32,
    pub(super) len: usize,
    pub(super) receiver: Option<u32>,
    /// The ip of the producing op.
    pub(super) op_ip: usize,
}

/// The value-slot store starting at `i`, if any (see [`ValUnit`]).
// Cost: O(1).
pub(super) fn val_unit(code: &CompiledCode, i: usize) -> Option<ValUnit> {
    let store = |at: usize| match (code.ops.get(at)?, code.ops.get(at + 1)?) {
        (OpCode::CheckReadOnly(_), OpCode::SetLocal(slot)) => Some(*slot),
        _ => None,
    };
    let unit = |producer, len, receiver| {
        Some(ValUnit {
            producer,
            slot: store(i + len - 2)?,
            len,
            receiver,
            op_ip: i + len - 3,
        })
    };
    match code.ops.get(i)? {
        OpCode::NqpOp { id, arity } => {
            match (crate::runtime::nqp_op_ids::nqp_op_name(*id), *arity) {
                ("hash", 0) => unit(ValProducer::Hash, 3, None),
                ("atkey", 2) => unit(ValProducer::AtKey, 3, None),
                _ => None,
            }
        }
        OpCode::NqpCreateC(_) => unit(ValProducer::Create, 3, None),
        OpCode::GetLocal(r) => {
            let (OpCode::LoadConst(_), OpCode::NqpAttrC(site)) =
                (code.ops.get(i + 1)?, code.ops.get(i + 2)?)
            else {
                return None;
            };
            (site.class.is_none()
                && !site.site.name.code_do
                && site.site.kind == crate::runtime::nqp_attr::NqpAttrSiteKind::Get)
                .then_some(())?;
            unit(ValProducer::GetAttr, 5, Some(*r))
        }
        _ => None,
    }
}

/// The `SetLocal` at `i` ends a [`val_unit`].
// Cost: O(1).
pub(super) fn is_val_store(code: &CompiledCode, i: usize) -> bool {
    [2, 4].iter().any(|&back| {
        i.checked_sub(back)
            .and_then(|p| val_unit(code, p))
            .is_some_and(|u| {
                p_end(&u) == i
                    && matches!(code.ops.get(i), Some(OpCode::SetLocal(t)) if *t == u.slot)
            })
    })
}

/// The ip of a unit's `SetLocal`.
// Cost: O(1).
fn p_end(u: &ValUnit) -> usize {
    u.op_ip + 2
}

/// The slots of `stores` (the targets of each value-slot store) that the
/// region names nowhere else: `used` holds one entry per op naming a slot,
/// each value-slot store included. None when the region calls anything.
// Cost: O(s * u), s = stores, u = entries of `used`.
pub(super) fn val_slots(stores: &[u32], used: &[u32], receivers: &[u32], calls: bool) -> Vec<u32> {
    // A `GetAttr` receiver read live by the helper must not be a carried
    // slot (whose writes the kernel defers): no other op may name it.
    if calls || receivers.iter().any(|r| used.contains(r)) {
        return Vec::new();
    }
    let count = |xs: &[u32], s: u32| xs.iter().filter(|&&x| x == s).count();
    let mut out: Vec<u32> = stores
        .iter()
        .copied()
        .filter(|&s| count(used, s) == count(stores, s))
        .collect();
    out.sort_unstable();
    out.dedup();
    out
}

impl Interpreter {
    /// Whether the region's `nqp::create` value-slot stores (in `segments`)
    /// each resolve, now, to a class whose `nqp::create` makes a plain
    /// instance and runs no user code, as K3 requires of its virtual objects.
    // Cost: O(n), n = ops of the region, plus one memo probe per create.
    pub(super) fn val_creates_ok(
        &mut self,
        code: &CompiledCode,
        segments: &[(usize, usize, usize)],
    ) -> bool {
        if self.types.registry_has_destroy_methods() {
            return segments.iter().all(|&(s, e, _)| {
                (s..e).all(
                    |i| !matches!(val_unit(code, i), Some(u) if u.producer == ValProducer::Create),
                )
            });
        }
        for &(start, end, _) in segments {
            for i in start..end {
                let Some(u) = val_unit(code, i) else {
                    continue;
                };
                if u.producer != ValProducer::Create {
                    continue;
                }
                let OpCode::NqpCreateC(site) = &code.ops[u.op_ip] else {
                    return false;
                };
                let Some(class) = site.cached(self.types.registry_write_generation()) else {
                    return false;
                };
                if !self.class_operand_unbound(site)
                    || self.types.uninstantiable_error_sym(class).is_some()
                    || !self.nqp_creates_plain_instance(class)
                {
                    return false;
                }
            }
        }
        true
    }

    /// Whether local `slot`, holding `v`, can be a value slot of a run (see
    /// the module docs).
    // Cost: O(s + o) latches, s / o = the chunk's `state` / `our` locals,
    // plus one env probe.
    pub(super) fn val_slot_ok(&self, code: &CompiledCode, slot: u32, v: &Value) -> bool {
        use crate::binding_desc::DeclaredConstraint;
        let idx = slot as usize;
        if code.declared_constraint(idx) != DeclaredConstraint::Untyped
            || code.needs_env_sync.get(idx).copied().unwrap_or(true)
            || code.state_locals.iter().any(|(s, _)| *s == idx)
            || code.our_locals.iter().any(|(s, _)| *s == idx)
            || code.local_attr_key(idx).is_some()
            || v.is_container_ref()
            || v.is_proxy_value()
            || !v.is_plain_scalar_store_slot()
            || !self.set_local_scalar_fast_metadata_clear(code, idx)
        {
            return false;
        }
        let name_sym = code.locals_sym.get(idx).copied();
        !self
            .env()
            .get_for(&code.locals[idx], name_sym)
            .is_some_and(|e| e.is_container_ref() || e.is_proxy_value())
    }
}

/// Produce `b`'s value ([`ValProducer`]) into lane `lane`, answered as the
/// generic op answers:
/// - `Hash`: a fresh empty storage;
/// - `AtKey`: `atkey` of the `Str` constant `*out` on the carried hash in
///   local `a` (`atkey_in_bare_map`, null for a missing key); declines when
///   the local no longer holds an admitted hash;
/// - `Create`: `nqp_create` of the class the `NqpCreateC` at ip `*out`
///   resolved to, under the registry generation it still holds (declines
///   otherwise); the entry checked the class makes a plain instance;
/// - `GetAttr`: the `NqpAttrC` at ip `*out` on local `a`, read as `GetLocal`
///   reads it.
///
/// # Safety
/// `interp` is the live interpreter and `ctx` the loop context the kernel
/// entry passed in, with `ctx.code` the region's code; `lane` is one the
/// typing pass assigned; `out` is readable.
// Cost: O(1) for a storage; O(m) expected for `atkey`, m = chars of the key.
pub(super) unsafe extern "C" fn loop_val_produce(
    interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    lane: u32,
    a: i64,
    b: i64,
    out: *mut u64,
) -> u32 {
    // SAFETY: see the function's safety contract; the kernel holds no other
    // reference into the interpreter or the context while a helper runs.
    let (interp, ctx, word) = unsafe { (&mut *interp, &mut *ctx, *out) };
    let v = if b == ValProducer::Hash as i64 {
        Value::vm_hash(crate::value::ValueMap::default())
    } else if b == ValProducer::Create as i64 || b == ValProducer::GetAttr as i64 {
        // SAFETY: the chunk outlives the run.
        let code = unsafe { &*ctx.code };
        match val_op_value(interp, code, b, a as u32, word as usize) {
            Some(v) => v,
            None => return KERNEL_ELEM_DECLINE,
        }
    } else {
        // SAFETY: the chunk outlives the run.
        let code = unsafe { &*ctx.code };
        let Some(ValueView::Str(key)) = code.constants.get(word as usize).map(Value::view) else {
            return KERNEL_ELEM_DECLINE;
        };
        // An admitted hash holds bare values (`kernel_nqp_hash_ok`, re-checked
        // here), so `atkey_in_hash` answers from the map as it stands.
        let found = super::vm_loop_kernel_nqp_hash::with_hash(interp, a as u32, |h| {
            Some(crate::runtime::nqp_hash_key::atkey_in_bare_map(h, &key))
        });
        match found {
            Some(v) => v,
            None => return KERNEL_ELEM_DECLINE,
        }
    };
    // The same value again (a hash read that did not change) leaves the lane
    // as it is: storing it would change nothing the write-back can see.
    if !ctx.strv.cur[lane as usize].same_binding(&v) {
        ctx.strv.set(lane as usize, v);
    }
    KERNEL_ELEM_OK
}

/// A `Create` or `GetAttr` producer's value (see [`loop_val_produce`]).
// Cost: O(a) for a create, a = attributes of the class; O(1) for a read.
fn val_op_value(
    interp: &mut Interpreter,
    code: &CompiledCode,
    b: i64,
    a: u32,
    op_ip: usize,
) -> Option<Value> {
    use crate::runtime::nqp_attr::NqpAttrSiteNqpAttrExt;
    match code.ops.get(op_ip)? {
        OpCode::NqpCreateC(site) if b == ValProducer::Create as i64 => {
            // The entry checked the class makes a plain instance
            // (`val_creates_ok`), and a region with no call cannot change it.
            let class = site.cached(interp.types.registry_write_generation())?;
            Some(interp.create_plain_instance(class))
        }
        OpCode::NqpAttrC(site) if b == ValProducer::GetAttr as i64 => {
            use crate::runtime::nqp_attr::NqpAttrConvNqpAttrExt;
            // A slot `GetLocal` would push a plain clone of is read in place:
            // the same answer without a refcount round trip.
            let slot = interp
                .get_local_fast_slot(code, a as usize)
                .filter(|v| v.is_plain_local_read())
                .or_else(|| interp.get_local_plain_aggregate(code, a as usize));
            if let Some(slot) = slot {
                let obj = match slot.as_varref() {
                    Some((_, inner, _)) => inner,
                    None => slot,
                };
                return Some(
                    site.site
                        .conv
                        .read(crate::runtime::nqp_attr::nqp_getattr_named(
                            obj,
                            site.site.name,
                        )),
                );
            }
            interp.exec_get_local_op(code, a).ok()?;
            let obj = crate::vm::vm_call_helpers::unwrap_var_ref_value(interp.stack.pop()?);
            site.site.run(obj, None).ok()
        }
        _ => None,
    }
}

impl Walk<'_> {
    /// Type a value-slot store starting at `i` (its producer): the ip after
    /// its `SetLocal`, or `Some(None)` when `i` is not one.
    // Cost: O(1).
    pub(super) fn val_step(&mut self, i: usize, stack: &mut Vec<K>) -> Option<Option<usize>> {
        let Some(ValUnit {
            producer,
            slot,
            len,
            op_ip,
            ..
        }) = val_unit(self.code, i)
        else {
            return Some(None);
        };
        if self.t.slot_kind.get(&slot) != Some(&SlotKind::Val) {
            return Some(None);
        }
        if producer == ValProducer::AtKey {
            let K::StrConst(_) = stack.pop()? else {
                return None;
            };
            let K::HashRef(h) = stack.pop()? else {
                return None;
            };
            // A read after the hash's buffered write would have to look in
            // the buffer (ADR-9291 D8); K6 takes only reads before it.
            if self.t.hash.writes.iter().any(|w| w.1 == h) {
                return None;
            }
        }
        let OpCode::CheckReadOnly(n) = self.code.ops.get(op_ip + 1)? else {
            return None;
        };
        self.t.readonly_checks.push((false, *n));
        self.t.strv.slot_lanes.get(&slot)?;
        self.t.strv.written = true;
        Some(Some(i + len))
    }
}

impl Em<'_, '_> {
    /// Emit the value-slot store typed at `i` ([`Walk::val_step`]): one call
    /// of [`loop_val_produce`]; a decline bails.
    // Cost: O(1) instructions.
    pub(super) fn val_emit(
        &mut self,
        i: usize,
        stack: &mut Vec<(cranelift_codegen::ir::Value, K)>,
    ) -> Option<Option<usize>> {
        let Some(unit) = val_unit(self.code, i) else {
            return Some(None);
        };
        let (producer, slot) = (unit.producer, unit.slot);
        let Some(&lane) = self.strv.slot_lanes.get(&slot) else {
            return Some(None);
        };
        let (a, word) = match producer {
            ValProducer::Hash => (0, 0),
            ValProducer::Create => (0, unit.op_ip as u64),
            ValProducer::GetAttr => (i64::from(unit.receiver?), unit.op_ip as u64),
            ValProducer::AtKey => {
                let (_, K::StrConst(c)) = stack.pop()? else {
                    return None;
                };
                let (_, K::HashRef(h)) = stack.pop()? else {
                    return None;
                };
                (i64::from(h), u64::from(c))
            }
        };
        // A loop-invariant `getattr` / `atkey` (see [`val_memo_ok`]) runs
        // once per run.
        let memo = self.val_memo.get(&unit.op_ip).copied();
        let after = memo.map(|done| {
            let (call_blk, after) = (self.b.create_block(), self.b.create_block());
            let d = self.b.use_var(done);
            self.b.ins().brif(d, after, &[], call_blk, &[]);
            self.b.switch_to_block(call_blk);
            (done, after)
        });
        let cell =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let w = self.b.ins().iconst(types::I64, word as i64);
        self.b.ins().stack_store(self.ptr, w, cell, 0);
        let out = self.b.ins().stack_addr(self.ptr, cell, 0);
        let (interp, _) = self.elem_ptrs();
        let lane_v = self.b.ins().iconst(types::I32, i64::from(lane));
        let a = self.b.ins().iconst(types::I64, a);
        let b = self.b.ins().iconst(types::I64, producer as i64);
        let fp = self
            .b
            .ins()
            .iconst(self.ptr, loop_val_produce as *const () as i64);
        let call = self.b.ins().call_indirect(
            self.elem.read2,
            fp,
            &[interp, self.ctxp, lane_v, a, b, out],
        );
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
        if let Some((done, after)) = after {
            let one = self.b.ins().iconst(types::I64, 1);
            self.b.def_var(done, one);
            self.b.ins().jump(after, &[]);
            self.b.switch_to_block(after);
        }
        Some(Some(i + unit.len))
    }
}

/// Whether `op` is a call.
// Cost: O(1).
pub(super) fn op_calls(op: &OpCode) -> bool {
    matches!(
        op,
        OpCode::CallTrir { .. }
            | OpCode::CallDefined
            | OpCode::CallFunc { .. }
            | OpCode::CallFuncNamed { .. }
            | OpCode::CallMethod { .. }
            | OpCode::CallMethodMut { .. }
            | OpCode::CallMethodDynamic { .. }
            | OpCode::CallMethodDynamicMut { .. }
            | OpCode::CallOnValue { .. }
            | OpCode::CallOnCodeVar { .. }
    )
}

/// Whether `op` stores into an array or a hash, whose element may be a
/// container something else holds too.
// Cost: O(1).
pub(super) fn op_stores_element(op: &OpCode) -> bool {
    matches!(
        op,
        OpCode::IndexAssignLocal { .. }
            | OpCode::DeleteIndexNamed(..)
            | OpCode::PreIncrementIndex(..)
            | OpCode::PreDecrementIndex(..)
            | OpCode::PostIncrementIndex(..)
            | OpCode::PostDecrementIndex(..)
            | OpCode::ArrayPush { .. }
    )
}

/// The `getattr` and `atkey` value-slot stores of the region whose answer
/// cannot change
/// while the kernel runs, by producer ip, each with a "computed this run"
/// variable (0 at the start). The receiver is a local the region names
/// nowhere else (`val_unit`), so it holds one object for the whole run (an
/// `atkey`'s hash local is stored into nowhere in the region); the
/// region is call-free (a value slot needs that), and here also makes no
/// store an attribute, array, hash or binding could see: no call op, no
/// attribute bind, no element store, no nqp op but `hash` / `atkey`, no
/// `:=`, and no object program but reads. The attribute then holds the same
/// value at every iteration, and the lane already holds it after the first.
// Cost: O(i), i = region ops (compile time).
pub(super) fn val_memo_ok(
    b: &mut cranelift_frontend::FunctionBuilder<'_>,
    code: &CompiledCode,
    shape: &super::vm_loop_kernel_types::LoopShape,
    typed: &super::vm_loop_kernel_typing::Typed,
) -> std::collections::BTreeMap<usize, cranelift_frontend::Variable> {
    let mut out = std::collections::BTreeMap::new();
    let objs = &typed.objs;
    if !(objs.virts.is_empty()
        && objs.calls.is_empty()
        && objs.writes.is_empty()
        && objs.nqp_virts.is_empty()
        && typed.hash.writes.is_empty())
    {
        return out;
    }
    // Each candidate's producer ip and, for an `atkey`, its hash's local.
    let mut units: Vec<(usize, Option<u32>)> = Vec::new();
    let mut stored: Vec<u32> = Vec::new();
    for (start, end, _) in shape.segments() {
        let mut i = start;
        while i < end {
            if let Some(u) = val_unit(code, i) {
                stored.push(u.slot);
            }
            if let Some(u) = val_unit(code, i).filter(|u| {
                u.producer == ValProducer::GetAttr && typed.strv.slot_lanes.contains_key(&u.slot)
            }) {
                units.push((u.op_ip, None));
                i += u.len;
                continue;
            }
            // `GetLocal(h); LoadConst(key); atkey; CheckReadOnly; SetLocal`:
            // the hash `h` must hold one storage for the run (checked below).
            if let (Some(OpCode::GetLocal(h)), Some(OpCode::LoadConst(_)), Some(u)) =
                (code.ops.get(i), code.ops.get(i + 1), val_unit(code, i + 2))
                && u.producer == ValProducer::AtKey
                && typed.strv.slot_lanes.contains_key(&u.slot)
            {
                stored.push(u.slot);
                units.push((u.op_ip, Some(*h)));
                i += 2 + u.len;
                continue;
            }
            if super::vm_loop_kernel_bind::bind_site(code, i).is_some() {
                return out;
            }
            let pure = match &code.ops[i] {
                OpCode::NqpAttrC(site) => {
                    site.site.kind == crate::runtime::nqp_attr::NqpAttrSiteKind::Get
                }
                OpCode::NqpOp { id, .. } => matches!(
                    crate::runtime::nqp_op_ids::nqp_op_name(*id),
                    "hash" | "atkey" | "existskey"
                ),
                OpCode::SetLocal(s)
                | OpCode::SetLocalRaw(s)
                | OpCode::SetLocalDecl { slot: s, .. } => {
                    stored.push(*s);
                    true
                }
                op => !op_calls(op) && !op_stores_element(op),
            };
            if !pure {
                return out;
            }
            i += 1;
        }
    }
    for (ip, hash) in units {
        if hash.is_some_and(|h| stored.contains(&h)) {
            continue;
        }
        let v = b.declare_var(types::I64);
        let zero = b.ins().iconst(types::I64, 0);
        b.def_var(v, zero);
        out.insert(ip, v);
    }
    out
}
