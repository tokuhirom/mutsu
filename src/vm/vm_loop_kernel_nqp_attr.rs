//! Loop kernels: `nqp::getattr_i` / `nqp::getattr_n` on a carried object
//! (ADR-9291 D7, stage K1).
//!
//! The site is `GetLocal(obj); NqpAttrC { Get, conv Int|Num, class }` with a
//! folded bareword class operand. At entry it becomes an inline program of
//! one `InlineOp::Read` of the attribute's layout slot, the same read an
//! inlined accessor does (`vm_loop_kernel_obj`), so typing, emission, the
//! per-read guard and the bail are theirs.
//!
//! # Why the read answers what the op would
//!
//! The op (`exec_nqp_attr_op`, `nqp_getattr_named`) resolves its class
//! operand only for its effect, then reads the attribute under its bare key
//! from the plain instance's attribute map and converts it (`conv.read`).
//! The entry admits the site only when that is all it would do now:
//!
//! - the class operand's memo answers for the current registry write
//!   generation (so resolving it again fails nothing and changes nothing),
//!   and every read re-checks that generation (`loop_obj_read`);
//! - the object is a plain instance (not a `Match`, a cursor, a lazy match),
//!   its map has a layout and no undeclared key, and the bare key is a slot
//!   of that layout (the read re-checks the layout and the undeclared keys);
//! - the name is no container's element store and no `Capture` storage
//!   (`hash` / `list`), which the generic body answers;
//! - the value is an `Int` for `getattr_i` or a `Num` for `getattr_n`, the
//!   kinds for which `conv.read` hands the value back unchanged (the read
//!   re-checks the kind and bails otherwise).
//!
//! The region writes no object slot and runs no user code (the typing pass
//! declines anything else), so nothing between two reads changes the answer
//! but another thread, which the per-read guard covers. A scalar-replaced
//! receiver (`ObjVirt`) is not taken here.

use super::*;
use crate::opcode::kernel_slot::{InlineOp, ObjInline, SlotKind};
use crate::opcode_sites::{NqpAttrConv, NqpAttrSiteKind};

/// The local and the `NqpAttrC` ip of a typed attribute read at `i`
/// (`GetLocal(obj); NqpAttrC`), when its shape is one the kernel takes.
// Cost: O(1).
pub(super) fn nqp_attr_read_site(code: &CompiledCode, i: usize) -> Option<(u32, usize)> {
    let (slot, at) = nqp_receiver(code, i)?;
    let OpCode::NqpAttrC(csite) = code.ops.get(at)? else {
        return None;
    };
    let site = csite.site;
    (site.kind == NqpAttrSiteKind::Get
        && matches!(site.conv, NqpAttrConv::Int | NqpAttrConv::Num)
        && csite.class.as_ref().is_some_and(|c| c.effect_only)
        && !site.name.code_do
        && !site.name.container_storage
        && !crate::sym_in!(site.name.read_key, "hash" | "list"))
    .then_some((slot, at))
}

/// The receiver local at `i` of an nqp object op and the ip after it:
/// `GetLocal(obj)`, or `GetLocal(obj); nqp::decont`, which rakudo needs for
/// an object in a `Scalar`. A carried object is a plain instance or an
/// immutable binding cell the kernel looks through, so `decont` hands back
/// the same object.
// Cost: O(1).
pub(super) fn nqp_receiver(code: &CompiledCode, i: usize) -> Option<(u32, usize)> {
    let OpCode::GetLocal(slot) = *code.ops.get(i)? else {
        return None;
    };
    match code.ops.get(i + 1)? {
        OpCode::NqpOp { id, arity: 1 } if Some(*id) == decont_op_id() => Some((slot, i + 2)),
        _ => Some((slot, i + 1)),
    }
}

/// The op id of `nqp::decont`.
// Cost: O(1) after the first call.
fn decont_op_id() -> Option<u16> {
    static ID: std::sync::OnceLock<Option<u16>> = std::sync::OnceLock::new();
    *ID.get_or_init(|| crate::runtime::nqp_op_ids::nqp_op_id("decont"))
}

/// The local and the `NqpIsTypeC` ip of `nqp::istype(<local>, Type)` at `i`.
// Cost: O(1).
/// The type operand is folded into the op (`NqpIsTypeC`, a built-in type) or
/// is a bareword the op reads off the stack (`GetBareWord; NqpOp istype`, a
/// user type).
pub(super) fn nqp_istype_site(code: &CompiledCode, i: usize) -> Option<(u32, usize)> {
    let OpCode::GetLocal(slot) = *code.ops.get(i)? else {
        return None;
    };
    match code.ops.get(i + 1)? {
        OpCode::NqpIsTypeC(_) => Some((slot, i + 1)),
        OpCode::GetBareWord(..) => {
            let OpCode::NqpOp { id, arity: 2 } = *code.ops.get(i + 2)? else {
                return None;
            };
            (Some(id) == istype_op_id()).then_some((slot, i + 2))
        }
        _ => None,
    }
}

/// The op id of `nqp::istype`.
// Cost: O(1) after the first call.
fn istype_op_id() -> Option<u16> {
    static ID: std::sync::OnceLock<Option<u16>> = std::sync::OnceLock::new();
    *ID.get_or_init(|| crate::runtime::nqp_op_ids::nqp_op_id("istype"))
}

/// Either typed site this module takes at `i`.
// Cost: O(1).
pub(super) fn nqp_obj_site(code: &CompiledCode, i: usize) -> Option<(u32, usize)> {
    nqp_attr_read_site(code, i).or_else(|| nqp_istype_site(code, i))
}

/// The guard check of an `InlineOp::Checked` answer: the registry
/// generations and spec gate epoch are still the entry's. Its operands are
/// [`super::vm_loop_kernel_obj::loop_obj_read`]'s, unused but `ctx`.
///
/// # Safety
/// `interp` is the live interpreter and `ctx` the loop context the kernel
/// entry passed in.
pub(super) unsafe extern "C" fn loop_obj_checked(
    interp: *mut Interpreter,
    ctx: *const super::vm_loop_kernel_compile::LoopCtx,
    _slot: u32,
    _a: i64,
    _b: i64,
    _out: *mut u64,
) -> u32 {
    // SAFETY: see the function's safety contract; the interpreter is only
    // read here.
    let (interp, guard) = unsafe { (&*interp, (*ctx).obj_guard) };
    if super::vm_loop_kernel_obj::obj_guard_holds(interp, guard) {
        super::vm_loop_kernel_obj::OBJ_READ_OK
    } else {
        super::vm_loop_kernel_obj::OBJ_READ_DECLINE
    }
}

/// The object a carried local holds for an attribute read: the value
/// itself when it reads plainly, or the instance an immutable binding cell
/// (`$c := <object>`) holds. `None` for any other container.
// Cost: O(1), one lock for a binding cell.
pub(super) fn bound_object(held: &Value) -> Option<Value> {
    match held.view() {
        ValueView::ContainerRef(cell) => {
            if cell.readonly_kind() != Some(crate::ast::ReadonlyKind::Immutable) {
                return None;
            }
            let inner = cell
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone();
            inner.plain_instance_class().map(|_| inner)
        }
        _ => held.is_plain_local_read().then(|| held.clone()),
    }
}

impl Interpreter {
    /// `nqp::istype(<local>, Type)` at `ip` on the carried object in its
    /// local, answered now. The object's class cannot change in the region
    /// (its slot is never written and no user code runs), so only the type
    /// registry can move the answer, which each use re-checks
    /// (`InlineOp::Checked`). The answer is the op's own
    /// (`nqp_istype_answer`, on the decontainerized operands).
    // Cost: O(1) plus one type check.
    pub(super) fn nqp_istype_inline(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<ObjInline> {
        let (slot, call_ip) = nqp_istype_site(code, ip)?;
        // The type operand: the folded type object, or the bareword's memo
        // answer (what its `GetBareWord` pushes now).
        let ty = match (&code.ops[ip + 1], &code.ops[call_ip]) {
            (_, OpCode::NqpIsTypeC(site)) => site.ty.clone(),
            (&OpCode::GetBareWord(name_idx, _), OpCode::NqpOp { .. }) => {
                if !self.push_bare_word_memo_hit(code, name_idx) {
                    return None;
                }
                let ty = self.stack.pop()?;
                ty.package_symbol()?;
                ty
            }
            _ => return None,
        };
        let held = self.get_local_fast_slot(code, slot as usize)?;
        let obj = bound_object(held)?;
        if obj.plain_instance_class()? == crate::sym!("Match") || obj.is_lazy_match_value() {
            return None;
        }
        let answer = self.nqp_istype_answer(&obj, &ty);
        Some(ObjInline {
            ip: ip as u32,
            call_ip: call_ip as u32,
            ops: vec![InlineOp::Checked(i64::from(answer))].into_boxed_slice(),
            result: SlotKind::Int,
            strs: Box::default(),
        })
    }

    /// The inline program of the attribute read at `ip` on the carried object
    /// in its local, resolved now: see the module docs. `None` declines the
    /// region.
    // Cost: O(1).
    pub(super) fn nqp_attr_inline(&self, code: &CompiledCode, ip: usize) -> Option<ObjInline> {
        let (slot, call_ip) = nqp_attr_read_site(code, ip)?;
        let OpCode::NqpAttrC(csite) = &code.ops[call_ip] else {
            return None;
        };
        let class = csite.class.as_ref()?;
        class.cached(self.types.registry_write_generation())?;
        // nqp code binds its objects (`my $c := nqp::create(C)`): the slot
        // then holds an immutable binding cell around the instance, which
        // nothing can store through, so the read looks through it.
        let held = self.get_local_fast_slot(code, slot as usize)?;
        let obj = &bound_object(held)?;
        let class_name = obj.plain_instance_class()?;
        if class_name == crate::sym!("Match") || obj.is_lazy_match_value() {
            return None;
        }
        let want_num = csite.site.conv == NqpAttrConv::Num;
        let ValueView::Instance { attributes, .. } = obj.view() else {
            return None;
        };
        let (layout, attr) = attributes.peek(|map| {
            let layout = map.layout()?;
            if map.has_undeclared() {
                return None;
            }
            let attr = layout.slot_of(csite.site.name.read_key)?;
            let kind_ok = match map.slot_vivify(attr)?.view() {
                ValueView::Int(_) => !want_num,
                ValueView::Num(_) => want_num,
                _ => false,
            };
            kind_ok.then(|| (layout.id(), attr))
        })?;
        Some(ObjInline {
            ip: ip as u32,
            call_ip: call_ip as u32,
            ops: vec![InlineOp::Read {
                slot,
                layout,
                attr: u32::try_from(attr).ok()?,
                num: want_num,
            }]
            .into_boxed_slice(),
            result: if want_num {
                SlotKind::Num
            } else {
                SlotKind::Int
            },
            strs: Box::default(),
        })
    }
}
