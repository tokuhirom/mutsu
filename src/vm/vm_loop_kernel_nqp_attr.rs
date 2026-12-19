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
    let OpCode::GetLocal(slot) = *code.ops.get(i)? else {
        return None;
    };
    let OpCode::NqpAttrC(csite) = code.ops.get(i + 1)? else {
        return None;
    };
    let site = csite.site;
    (site.kind == NqpAttrSiteKind::Get
        && matches!(site.conv, NqpAttrConv::Int | NqpAttrConv::Num)
        && csite.class.as_ref().is_some_and(|c| c.effect_only)
        && !site.name.code_do
        && !site.name.container_storage
        && !crate::sym_in!(site.name.read_key, "hash" | "list"))
    .then_some((slot, i + 1))
}

impl Interpreter {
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
        if !self.get_local_reads_plain_clone(code, slot as usize) {
            return None;
        }
        let obj = self.locals.get(slot as usize)?;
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
