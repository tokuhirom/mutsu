//! Loop kernels: `nqp::bindattr_i` / `nqp::bindattr_n` on a carried object
//! (ADR-9291 D7, stage K2), written through a per-iteration store buffer.
//! `nqp::bindattr` of an `Int` / `Num` into an attribute holding that kind
//! at entry goes the same way: the op's store of such a value is the same
//! `bind_attr_through` (`nqp_bindattr_named`), and it keeps the slot's kind.
//!
//! The site is `GetLocal(obj) ... <value> ... NqpAttrC { Bind, conv
//! Int|Num|Obj }` with a folded bareword class operand. The typing pass types the receiver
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
//! first re-checks every flagged entry ([`loop_obj_write_check`](super::vm_loop_kernel_nqp_commit::loop_obj_write_check): the
//! registry generations and spec epoch, the receiver's layout, no undeclared
//! key, the slot's current kind) and bails if any fails; only then does it
//! write every flagged entry ([`loop_obj_write`](super::vm_loop_kernel_nqp_commit::loop_obj_write)), which cannot fail. The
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
use super::vm_loop_kernel_typing::Walk;
use super::*;
use crate::opcode::kernel_slot::{InlineOp, ObjVirt, ObjWrite, SlotKind};
use crate::opcode_sites::{NqpAttrConv, NqpAttrSiteKind};

/// Whether the op at `i` is an attribute bind the kernel takes, and whether
/// it binds a `Num`: `Some(false)` / `Some(true)` for `bindattr_i` /
/// `bindattr_n`, `None` for `nqp::bindattr`, whose kind is the one the
/// attribute holds at entry (an `Int` or a `Num`, which the bound value must
/// keep, as for the native forms).
// Cost: O(1).
pub(super) fn nqp_attr_bind_site(code: &CompiledCode, i: usize) -> Option<Option<bool>> {
    match nqp_bind_site_conv(code, i)? {
        NqpAttrConv::Int => Some(Some(false)),
        NqpAttrConv::Num => Some(Some(true)),
        NqpAttrConv::Obj => Some(None),
        _ => None,
    }
}

/// Whether slot `attr` of instance `obj` holds a `Num` (`Some(true)`) or an
/// `Int` (`Some(false)`); `None` for anything else.
// Cost: O(1).
fn slot_num_kind(obj: &Value, attr: usize) -> Option<bool> {
    let ValueView::Instance { attributes, .. } = obj.view() else {
        return None;
    };
    attributes.peek(|map| match map.slot_vivify(attr)?.view() {
        ValueView::Int(_) => Some(false),
        ValueView::Num(_) => Some(true),
        _ => None,
    })
}

/// The conversion of the attribute bind at `i` the kernel may take: a native
/// one (`bindattr_i` / `_n`), or `nqp::bindattr` (`Obj`), which only an
/// `nqp::create` object's lane takes (ADR-9291 K3).
// Cost: O(1).
pub(super) fn nqp_bind_site_conv(code: &CompiledCode, i: usize) -> Option<NqpAttrConv> {
    let OpCode::NqpAttrC(csite) = code.ops.get(i)? else {
        return None;
    };
    let site = csite.site;
    (site.kind == NqpAttrSiteKind::Bind
        && matches!(
            site.conv,
            NqpAttrConv::Int | NqpAttrConv::Num | NqpAttrConv::Obj
        )
        && csite.class.as_ref().is_some_and(|c| c.effect_only)
        && !site.name.code_do
        && !site.name.container_storage
        && site
            .name
            .write_key
            .is_some_and(|k| !crate::sym_in!(k, "hash" | "list")))
    .then_some(site.conv)
}

/// The instance a carried local holds, as `f` sees it: the value itself, or
/// the one an immutable binding cell around it holds (`$c := <object>`).
// Cost: O(1) plus `f`; one lock for a binding cell.
pub(super) fn with_object<R>(held: &Value, f: impl FnOnce(&Value) -> Option<R>) -> Option<R> {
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
pub(super) fn write_target_ok(obj: &Value, layout: u32, attr: usize, num: bool) -> Option<()> {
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
        virts: &[ObjVirt],
    ) -> Option<Vec<ObjWrite>> {
        let generation = self.types.registry_write_generation();
        // An `nqp::create` object's binds are its lanes' (ADR-9291 K3), and
        // a bind no carried object answers may be one of them: the typing
        // pass declines it otherwise.
        let is_virt = |slot: u32| virts.iter().any(|v| v.slot == slot);
        let nqp_virts = virts.iter().any(|v| v.bare_ip == u32::MAX);
        let mut out = Vec::new();
        for &ip in sites {
            let Some(conv_num) = nqp_attr_bind_site(code, ip as usize) else {
                continue;
            };
            let OpCode::NqpAttrC(csite) = &code.ops[ip as usize] else {
                return None;
            };
            csite.class.as_ref()?.cached(generation)?;
            let key = csite.site.name.write_key?;
            let before = out.len();
            for &(slot, kind) in carried {
                if kind != SlotKind::Obj || is_virt(slot) {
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
                    let num = conv_num.or_else(|| slot_num_kind(obj, attr))?;
                    write_target_ok(obj, layout, attr, num)?;
                    Some((layout, attr, num))
                });
                if let Some((layout, attr, num)) = found {
                    out.push(ObjWrite {
                        call_ip: ip,
                        slot,
                        layout,
                        attr: u32::try_from(attr).ok()?,
                        num,
                    });
                }
            }
            // An `nqp::bindattr` no carried object answers stays what it was
            // before K2 took it: another mechanism's (a construction's lane)
            // or the typing pass's decline.
            if out.len() == before && !nqp_virts && conv_num.is_some() {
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
                if kind == SlotKind::Obj
                    && slot != w.slot
                    && !is_virt(slot)
                    && id_of(slot) == Some(id)
                {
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
        // A bind or read on an `nqp::create` object is a lane's (ADR-9291 K3).
        if !objs.nqp_virts.is_empty()
            && let Some(next) = self.nqp_virt_step(i, stack)?
        {
            return Some(Some(next));
        }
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
                if nqp_attr_bind_site(self.code, i).is_none() {
                    return Some(None);
                }
                let value = stack.pop()?;
                let K::ObjRef(slot) = stack.pop()? else {
                    return None;
                };
                let w = objs
                    .writes
                    .iter()
                    .position(|w| w.call_ip as usize == i && w.slot == slot)?;
                let (target, num) = ((slot, objs.writes[w].attr), objs.writes[w].num);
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
        if !self.objs.nqp_virts.is_empty()
            && let Some(next) = self.nqp_virt_emit(i, stack)?
        {
            return Some(Some(next));
        }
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
}

use cranelift_codegen::ir::{InstBuilder, Value as ClValue, types};
