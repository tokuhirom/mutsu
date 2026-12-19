//! Loop kernels: value slots (ADR-9291 Amendment 3, D9 and D10, stage K6).
//!
//! A carried scalar the region only stores into, each store the result of an
//! object-valued nqp op (`$t = nqp::hash()`, `$t = nqp::atkey($h, 'k')`), is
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
//!   op naming it is a store of a [`val_site`] (the producer, its readonly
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
}

/// The producer at `i` when `i..i + 3` is `<producer>; CheckReadOnly(_);
/// SetLocal(slot)`: the producer and the slot.
// Cost: O(1).
pub(super) fn val_site(code: &CompiledCode, i: usize) -> Option<(ValProducer, u32)> {
    let OpCode::NqpOp { id, arity } = code.ops.get(i)? else {
        return None;
    };
    let producer = match (crate::runtime::nqp_op_ids::nqp_op_name(*id), *arity) {
        ("hash", 0) => ValProducer::Hash,
        ("atkey", 2) => ValProducer::AtKey,
        _ => return None,
    };
    let (OpCode::CheckReadOnly(_), OpCode::SetLocal(slot)) =
        (code.ops.get(i + 1)?, code.ops.get(i + 2)?)
    else {
        return None;
    };
    Some((producer, *slot))
}

/// The `SetLocal` at `i` stores a [`val_site`]'s result.
// Cost: O(1).
pub(super) fn is_val_store(code: &CompiledCode, i: usize) -> bool {
    i.checked_sub(2)
        .and_then(|p| val_site(code, p))
        .is_some_and(|(_, s)| matches!(code.ops.get(i), Some(OpCode::SetLocal(t)) if *t == s))
}

/// The slots of `stores` (the targets of each value-slot store) that the
/// region names nowhere else: `used` holds one entry per op naming a slot,
/// each value-slot store included. None when the region calls anything.
// Cost: O(s * u), s = stores, u = entries of `used`.
pub(super) fn val_slots(stores: &[u32], used: &[u32], calls: bool) -> Vec<u32> {
    if calls {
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

/// Produce `b`'s value ([`ValProducer`]) into lane `lane`: a fresh empty
/// storage, or `atkey` of the `Str` constant `*out` on the carried hash in
/// local `a`, answered as the generic op answers (`atkey_in_hash`, null for
/// a missing key). Declines when the local no longer holds an admitted hash.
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
    let (interp, ctx, word) = unsafe { (&*interp, &mut *ctx, *out) };
    let v = if b == ValProducer::Hash as i64 {
        Value::vm_hash(crate::value::ValueMap::default())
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

impl Walk<'_> {
    /// Type a value-slot store starting at `i` (its producer): the ip after
    /// its `SetLocal`, or `Some(None)` when `i` is not one.
    // Cost: O(1).
    pub(super) fn val_step(&mut self, i: usize, stack: &mut Vec<K>) -> Option<Option<usize>> {
        let Some((producer, slot)) = val_site(self.code, i) else {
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
        let OpCode::CheckReadOnly(n) = self.code.ops.get(i + 1)? else {
            return None;
        };
        self.t.readonly_checks.push((false, *n));
        self.t.strv.slot_lanes.get(&slot)?;
        self.t.strv.written = true;
        Some(Some(i + 3))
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
        let Some((producer, slot)) = val_site(self.code, i) else {
            return Some(None);
        };
        let Some(&lane) = self.strv.slot_lanes.get(&slot) else {
            return Some(None);
        };
        let (a, word) = match producer {
            ValProducer::Hash => (0, 0),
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
        Some(Some(i + 3))
    }
}
