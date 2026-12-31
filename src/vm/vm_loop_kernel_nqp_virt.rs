//! Loop kernels: an object nqp code creates each iteration, scalar-replaced
//! (ADR-9291 Amendment 1, stage K3).
//!
//! `$x := nqp::create(C)` in a loop body, where the loop reaches `$x` only
//! through `nqp::bindattr*` / `nqp::getattr_i` / `_n` / `nqp::istype`,
//! becomes lanes, one machine `Int` or `Num` per attribute the body binds:
//!
//! - **Creation.** The create site (`MarkScalarBindContext;
//!   MarkRebindContext; NqpCreateC; ContainerizePair; SetLocal`) runs
//!   unconditionally in the kernel's own body, before any other use of `$x`
//!   in the iteration. It builds nothing: the binds below fill the lanes.
//! - **Binds.** Each bind of `$x` writes its lane, unconditionally (so every
//!   lane is bound once per iteration, before any read of it).
//! - **Reads.** `nqp::getattr_i` / `_n` of a bound lane is the lane; `istype`
//!   is the entry's answer for the class (`vm_loop_kernel_nqp_attr`).
//! - **Exit.** The generic path leaves `$x` holding the last iteration's
//!   object. The exit (and a bail, from the lanes as the bailed iteration
//!   found them) builds it once: `nqp::create` of the class, then each
//!   lane's own bind site run on it, then the `:=` store the site makes. A
//!   run that completed no iteration leaves `$x` as it was.
//!
//! No class may declare a `DESTROY` (the number of objects built is then not
//! observable), and the class must create by its REPR (`CreateKind::Create`).
//! The entry reads the layout from the object the slot holds (the generic
//! iterations before the entry built it at the same site), as constructions
//! do (`vm_loop_kernel_virt`).

use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_nqp_attr::nqp_receiver;
use super::vm_loop_kernel_nqp_write::{nqp_bind_site_conv, with_object};
use super::vm_loop_kernel_types::K;
use super::vm_loop_kernel_typing::Walk;
use super::*;
use crate::opcode::kernel_slot::{InlineOp, NqpVirt, ObjVirt, SlotKind};
use crate::opcode_sites::NqpAttrConv;
use cranelift_codegen::ir::{InstBuilder, Value as ClValue};

/// The most attributes an `nqp::create` object's lanes hold.
const MAX_NQP_LANES: usize = 8;

/// The local that `$x := nqp::create(C)` starting at `i` binds.
// Cost: O(1).
pub(super) fn nqp_create_site(code: &CompiledCode, i: usize) -> Option<u32> {
    nqp_create_site_len(code, i).map(|(slot, _)| slot)
}

/// The local that `$x := nqp::create(C)` starting at `i` binds, and the
/// site's op count: the general store (`ContainerizePair; SetLocal`), or the
/// value bind ADR-9291 K0 fuses it into (`BindLocalValue`, marks kept).
// Cost: O(1).
pub(super) fn nqp_create_site_len(code: &CompiledCode, i: usize) -> Option<(u32, usize)> {
    let head = code.ops.get(i..i + 3)?;
    if !matches!(
        head,
        [
            OpCode::MarkScalarBindContext,
            OpCode::MarkRebindContext { .. },
            OpCode::NqpCreateC(_),
        ]
    ) {
        return None;
    }
    match code.ops.get(i + 3..)? {
        [OpCode::ContainerizePair, OpCode::SetLocal(slot), ..] => Some((*slot, 5)),
        [
            OpCode::BindLocalValue {
                target,
                marks_folded: false,
            },
            ..,
        ] => Some((*target, 4)),
        _ => None,
    }
}

impl Interpreter {
    /// The `nqp::create` objects of the region at `sites` the kernel
    /// scalar-replaces, resolved now, with their `virts` entries. `None`
    /// declines the region.
    // Cost: O(c * s), c = create sites, s = sites; once per loop entry.
    pub(super) fn loop_nqp_virts(
        &mut self,
        code: &CompiledCode,
        sites: &[u32],
        carried: &[(u32, SlotKind)],
    ) -> Option<(Vec<ObjVirt>, Vec<NqpVirt>)> {
        let mut virts = Vec::new();
        let mut nqp = Vec::new();
        for &ip in sites {
            let Some(slot) = nqp_create_site(code, ip as usize) else {
                continue;
            };
            if nqp.iter().any(|v: &NqpVirt| v.slot == slot)
                || !carried.contains(&(slot, SlotKind::Obj))
                || self.types.registry_has_destroy_methods()
            {
                return None;
            }
            let OpCode::NqpCreateC(csite) = &code.ops[ip as usize + 2] else {
                return None;
            };
            let class = csite.cached(self.types.registry_write_generation())?;
            if !self.class_operand_unbound(csite)
                || self.types.uninstantiable_error_sym(class).is_some()
                || !self.nqp_creates_plain_instance(class)
            {
                return None;
            }
            // The layout, as the object the previous iteration built has it.
            let held = self.get_local_fast_slot(code, slot as usize)?;
            let layout = with_object(held, |obj| {
                if obj.plain_instance_class()? != class || obj.is_lazy_match_value() {
                    return None;
                }
                let ValueView::Instance { attributes, .. } = obj.view() else {
                    return None;
                };
                attributes.peek(|map| {
                    let l = map.layout()?;
                    (!map.has_undeclared()).then(|| l.clone())
                })
            })?;
            // A lane for each attribute some bind of the region names, bound
            // by the first such bind (one conversion per attribute).
            let (mut attrs, mut binds, mut convs) = (Vec::new(), Vec::new(), Vec::new());
            for &b in sites {
                let Some(conv) = nqp_bind_site_conv(code, b as usize) else {
                    continue;
                };
                let OpCode::NqpAttrC(bsite) = &code.ops[b as usize] else {
                    return None;
                };
                let Some(attr) = layout.slot_of(bsite.site.name.write_key?) else {
                    continue;
                };
                let attr = u32::try_from(attr).ok()?;
                match attrs.iter().position(|&a| a == attr) {
                    Some(k) if convs[k] != conv => return None,
                    Some(_) => {}
                    None => {
                        attrs.push(attr);
                        binds.push(b);
                        convs.push(conv);
                    }
                }
            }
            if attrs.len() > MAX_NQP_LANES {
                return None;
            }
            virts.push(ObjVirt {
                bare_ip: u32::MAX,
                call_ip: u32::MAX,
                slot,
                layout: layout.id(),
                attrs: attrs.into(),
                class,
            });
            nqp.push(NqpVirt {
                mark_ip: ip,
                slot,
                class,
                binds: binds.into(),
            });
        }
        // A method call on such an object would need the object.
        for &ip in sites {
            if let Some(shape) = code.borrow_call_site(ip as usize)
                && shape
                    .slots()
                    .iter()
                    .any(|s| nqp.iter().any(|v| v.slot == *s))
            {
                return None;
            }
        }
        Some((virts, nqp))
    }

    /// Store each `nqp::create` object of `info` as the generic path leaves
    /// it after the run's last completed iteration, from its lane words
    /// (`words`, laid out as the exit and the bail store them: every
    /// scalar-replaced object's lanes, in `virt_decls` order).
    // Cost: O(v * (a + n)), v = such objects, a = lanes, n = attributes.
    pub(super) fn nqp_virt_writeback(
        &mut self,
        code: &CompiledCode,
        info: &crate::opcode::kernel_slot::LoopKernelInfo,
        words: &[u64],
    ) -> Result<(), RuntimeError> {
        let mut word = 0;
        for (_, slot, kinds) in info.virt_decls.iter() {
            let Some(lanes) = words.get(word..word + kinds.len()) else {
                break;
            };
            word += kinds.len();
            let Some(nv) = info.objs.nqp_virt_of(*slot) else {
                continue;
            };
            let obj = self.nqp_create(Value::package(nv.class))?;
            for ((&bind_ip, kind), &w) in nv.binds.iter().zip(kinds.iter()).zip(lanes) {
                let value = match kind {
                    SlotKind::Int => Value::int(w as i64),
                    SlotKind::Num => Value::num(f64::from_bits(w)),
                    // A lane no bind of the object wrote: the attribute keeps
                    // what `nqp::create` gave it.
                    _ => continue,
                };
                let OpCode::NqpAttrC(bsite) = &code.ops[bind_ip as usize] else {
                    continue;
                };
                use crate::runtime::nqp_attr::NqpAttrSiteNqpAttrExt;
                bsite.site.run(obj.clone(), Some(value))?;
            }
            // The site's own `:=` store.
            self.scalar_bind_context().set(true);
            self.rebind_context().set(true);
            self.stack.push(obj);
            self.exec_set_local_op(code, *slot)?;
            self.publish_state_local(code, *slot);
        }
        Ok(())
    }
}

impl Walk<'_> {
    /// Type a create site, or a bind's receiver read or bind on an
    /// `nqp::create` object, at `i`: the ip after it, or `Some(None)` when `i`
    /// is none of these. `None` declines.
    // Cost: O(v + a), v = such objects, a = lanes.
    pub(super) fn nqp_virt_step(&mut self, i: usize, stack: &mut Vec<K>) -> Option<Option<usize>> {
        let objs = self.objs;
        if let Some(nv) = objs.nqp_virts.iter().find(|v| v.mark_ip as usize == i) {
            // Unconditional, once per iteration, before any other use.
            let slot = nv.slot;
            if self.depth != 0 || self.live.contains(&slot) {
                return None;
            }
            self.live.push(slot);
            let lanes = objs.virt_of(slot)?.attrs.len();
            self.t
                .virt_lanes
                .entry(slot)
                .or_insert_with(|| vec![SlotKind::Obj; lanes]);
            self.t.virt_decls.push((i as u32, slot));
            return Some(Some(i + nqp_create_site_len(self.code, i)?.1));
        }
        match self.code.ops.get(i)? {
            // A bind's receiver; a read or `istype` starts an inlined read
            // (`obj_step`), and any other read of the slot declines there.
            OpCode::GetLocal(s)
                if objs.nqp_virt_of(*s).is_some()
                    && !objs.inlines.iter().any(|o| o.ip as usize == i) =>
            {
                if !self.live.contains(s) {
                    return None;
                }
                stack.push(K::ObjRef(*s));
                Some(Some(nqp_receiver(self.code, i)?.1))
            }
            OpCode::NqpAttrC(_) if stack.len() >= 2 => {
                let K::ObjRef(slot) = stack[stack.len() - 2] else {
                    return Some(None);
                };
                if objs.nqp_virt_of(slot).is_none() {
                    return Some(None);
                }
                let conv = nqp_bind_site_conv(self.code, i)?;
                let value = stack.pop()?;
                stack.pop();
                let lane = bind_lane(self.code, objs, slot, i)?;
                let kind = match (conv, value) {
                    (NqpAttrConv::Int | NqpAttrConv::Obj, K::Int) => SlotKind::Int,
                    (NqpAttrConv::Num | NqpAttrConv::Obj, K::Num) => SlotKind::Num,
                    _ => return None,
                };
                // Unconditional and once per iteration: every lane holds
                // this iteration's value wherever it is read or built.
                if self.depth != 0 || self.t.nqp_virt_bound.contains(&(slot, lane)) {
                    return None;
                }
                let kinds = self.t.virt_lanes.get_mut(&slot)?;
                match kinds.get(lane)? {
                    SlotKind::Obj => kinds[lane] = kind,
                    k if *k == kind => {}
                    _ => return None,
                }
                self.t.nqp_virt_bound.push((slot, lane));
                stack.push(value);
                Some(Some(i + 1))
            }
            _ => Some(None),
        }
    }

    /// Whether an inlined read `ops` at `i` may run: on an `nqp::create`
    /// object, only after its creation in this iteration and, for an
    /// attribute, after that lane's bind.
    // Cost: O(o * b), o = the read's ops, b = lanes bound so far.
    pub(super) fn nqp_virt_read_ok(&self, i: usize, ops: &[InlineOp]) -> bool {
        if self.objs.nqp_virts.is_empty() {
            return true;
        }
        if let Some((s, _)) = super::vm_loop_kernel_nqp_attr::nqp_istype_site(self.code, i)
            && self.objs.nqp_virt_of(s).is_some()
            && !self.live.contains(&s)
        {
            return false;
        }
        ops.iter().all(|op| match *op {
            InlineOp::Read { slot, attr, .. } | InlineOp::ReadStr { slot, attr, .. } => {
                if self.objs.nqp_virt_of(slot).is_none() {
                    return true;
                }
                let Some(lane) = self
                    .objs
                    .virt_of(slot)
                    .and_then(|v| v.attrs.iter().position(|&a| a == attr))
                else {
                    return false;
                };
                self.live.contains(&slot) && self.t.nqp_virt_bound.contains(&(slot, lane))
            }
            _ => true,
        })
    }
}

impl Em<'_, '_> {
    /// Emit a create site (nothing: the binds fill the lanes), or a bind's
    /// receiver read or bind on an `nqp::create` object, at `i`: the ip after
    /// it, or `Some(None)` when `i` is none of these.
    // Cost: O(1) instructions.
    pub(super) fn nqp_virt_emit(
        &mut self,
        i: usize,
        stack: &mut Vec<(ClValue, K)>,
    ) -> Option<Option<usize>> {
        if self.objs.nqp_virts.iter().any(|v| v.mark_ip as usize == i) {
            return Some(Some(i + nqp_create_site_len(self.code, i)?.1));
        }
        match self.code.ops.get(i)? {
            OpCode::GetLocal(s)
                if self.objs.nqp_virt_of(*s).is_some()
                    && !self.objs.inlines.iter().any(|o| o.ip as usize == i) =>
            {
                let placeholder = self.b.ins().iconst(cranelift_codegen::ir::types::I64, 0);
                stack.push((placeholder, K::ObjRef(*s)));
                Some(Some(nqp_receiver(self.code, i)?.1))
            }
            OpCode::NqpAttrC(_) if stack.len() >= 2 => {
                let (_, K::ObjRef(slot)) = stack[stack.len() - 2] else {
                    return Some(None);
                };
                if self.objs.nqp_virt_of(slot).is_none() {
                    return Some(None);
                }
                let (value, k) = stack.pop()?;
                stack.pop();
                let lane = bind_lane(self.code, &self.objs, slot, i)?;
                let (var, _) = *self.virt_vars.get(&slot)?.get(lane)?;
                self.b.def_var(var, value);
                stack.push((value, k));
                Some(Some(i + 1))
            }
            _ => Some(None),
        }
    }
}

/// The lane of the `nqp::create` object `slot` that the bind at `bind_ip`
/// writes: the one whose own bind names the same attribute.
// Cost: O(a), a = lanes.
fn bind_lane(
    code: &CompiledCode,
    objs: &crate::opcode::kernel_slot::ObjPrograms,
    slot: u32,
    bind_ip: usize,
) -> Option<usize> {
    let key = |ip: usize| match &code.ops[ip] {
        OpCode::NqpAttrC(c) => c.site.name.write_key,
        _ => None,
    };
    let want = key(bind_ip)?;
    objs.nqp_virt_of(slot)?
        .binds
        .iter()
        .position(|&b| key(b as usize) == Some(want))
}

/// Snapshot variables for the lanes of each `nqp::create` object, in
/// `virt_decls` order (`None` for a construction's), set from the lanes in
/// the current block (the loop header).
// Cost: O(l) instructions, l = such lanes.
pub(super) fn snapshot_lanes(
    b: &mut cranelift_frontend::FunctionBuilder<'_>,
    typed: &super::vm_loop_kernel_typing::Typed,
    virt_vars: &std::collections::BTreeMap<u32, Vec<(cranelift_frontend::Variable, K)>>,
) -> Option<Vec<Option<Vec<cranelift_frontend::Variable>>>> {
    let mut out = Vec::with_capacity(typed.virt_decls.len());
    for (_, slot) in &typed.virt_decls {
        if typed.objs.nqp_virt_of(*slot).is_none() {
            out.push(None);
            continue;
        }
        let kinds = typed.virt_lanes.get(slot)?;
        let mut snaps = Vec::with_capacity(kinds.len());
        for (&(lane, _), &k) in virt_vars.get(slot)?.iter().zip(kinds) {
            let snap = b.declare_var(lane_type(k));
            let v = b.use_var(lane);
            b.def_var(snap, v);
            snaps.push(snap);
        }
        out.push(Some(snaps));
    }
    Some(out)
}

/// Store each `nqp::create` object's lane snapshots (`snaps`, from
/// [`snapshot_lanes`]) at the words the exit stores its lanes in, from
/// `base` on.
// Cost: O(l) instructions, l = lanes.
pub(super) fn store_snapshots(
    b: &mut cranelift_frontend::FunctionBuilder<'_>,
    typed: &super::vm_loop_kernel_typing::Typed,
    snaps: &[Option<Vec<cranelift_frontend::Variable>>],
    buf: ClValue,
    base: usize,
) {
    let mf = cranelift_codegen::ir::MemFlagsData::trusted();
    let mut word = base;
    for ((_, slot), snap) in typed.virt_decls.iter().zip(snaps) {
        let lanes = typed.virt_lanes.get(slot).map_or(0, Vec::len);
        if let Some(snap) = snap {
            for (k, &var) in snap.iter().enumerate() {
                let v = b.use_var(var);
                b.ins().store(mf, v, buf, 8 * (word + k) as i32);
            }
        }
        word += lanes;
    }
}

/// The machine type of a lane of kind `k`.
// Cost: O(1).
fn lane_type(k: SlotKind) -> cranelift_codegen::ir::Type {
    if k == SlotKind::Num {
        cranelift_codegen::ir::types::F64
    } else {
        cranelift_codegen::ir::types::I64
    }
}
