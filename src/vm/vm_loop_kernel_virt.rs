//! Loop kernels: objects a loop body constructs and never lets escape,
//! scalar-replaced (ADR-22416 D2, D3, D6, stage E2).
//!
//! `my $v = C.new(k1 => e1, ..., kn => en)` in a loop body becomes `n`
//! lanes, one machine `Int` or `Num` per argument, when the construction
//! site's memo (`CtorKvSiteMemo`) stores every argument as it is into a slot
//! (`direct`) and runs no user code (`lazy_ok`), no class declares a
//! `DESTROY`, and every use of `$v` is an inlined call
//! (`vm_loop_kernel_obj`). Any other use of `$v` declines the region (the
//! typing pass refuses a plain read of an object slot), so no code can tell
//! that the object was never built. When the kernel finishes the loop, the
//! last iteration's object is built once from its lanes, by the same direct
//! construction the site runs, and stored into the declaration.
//!
//! A bail reruns the iteration on the generic path, which constructs the
//! object again from the start of the iteration: the kernel's lanes are
//! dropped, as its other declarations are (ADR-19288 D5).
//!
//! The entry resolves each construction against the site memo and the class
//! the `GetBareWord` answers now, and reads each attribute's layout slot and
//! the layout from the slot's previous object (the generic iterations before
//! the kernel's entry built it at the same site). A slot that holds no such
//! object declines this entry; the driver asks again later.

use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_obj::ObjGuard;
use super::vm_loop_kernel_types::{K, plain_decl};
use super::vm_loop_kernel_typing::Walk;
use super::*;
use crate::opcode::NamedArgsSpec;
use crate::opcode::kernel_slot::{InlineOp, ObjPrograms, ObjVirt, SlotKind};
use crate::runtime::CtorKvSiteMemo;
use cranelift_codegen::ir::{InstBuilder, Value as ClValue, types};
use std::collections::BTreeMap;
use std::sync::Arc;

/// The most arguments a scalar-replaced construction passes.
const MAX_VIRT_ARGS: usize = 8;

/// `C.new(k => e, ...)` at `ip`, every argument a named one in stack order,
/// whose value the next op stores into a fresh declaration: its spec and
/// the declared slot.
// Cost: O(a), a = arguments.
pub(super) fn ctor_site(code: &CompiledCode, ip: usize) -> Option<(&NamedArgsSpec, u32)> {
    let OpCode::CallMethodMut {
        name_idx,
        arity,
        target_slot: None,
        modifier_idx: None,
        quoted: false,
        named_spec_idx: Some(spec_idx),
        ..
    } = *code.ops.get(ip)?
    else {
        return None;
    };
    let OpCode::SetLocalDecl {
        slot,
        explicit_init: true,
        typechecked: false,
    } = *code.ops.get(ip + 1)?
    else {
        return None;
    };
    let spec = code.named_arg_specs.get(spec_idx as usize)?;
    (code.const_sym(name_idx) == crate::symbol::wk::new_method()
        && spec.keys.len() == arity as usize
        && spec.keys.len() <= MAX_VIRT_ARGS
        && spec
            .entries
            .iter()
            .enumerate()
            .all(|(k, e)| e.pos as usize == k))
    .then_some((spec, slot))
}

/// The `GetBareWord` (ip, name) right after the declaration of `slot` that
/// the construction at `call_ip` initializes.
// Cost: O(n), n = ops before `call_ip`.
fn ctor_bare(code: &CompiledCode, call_ip: usize, slot: u32) -> Option<(usize, u32)> {
    let decl = (0..call_ip)
        .rev()
        .find(|&d| plain_decl(&code.ops[d]) == Some(slot))?;
    match code.ops.get(decl + 1)? {
        OpCode::GetBareWord(name_idx, _) if decl + 1 < call_ip => Some((decl + 1, *name_idx)),
        _ => None,
    }
}

impl Interpreter {
    /// What the region at `sites` computes about objects, resolved now: the
    /// scalar-replaced constructions (with their site memos, in the same
    /// order) and the inlined calls, and the guard they were resolved under.
    /// `None` declines the region.
    // Cost: O(s * k + m), s = sites, k = kernel ops, m = method-table rows
    // (the `DESTROY` scan, only with a construction); once per loop entry.
    pub(super) fn loop_objs(
        &mut self,
        code: &CompiledCode,
        sites: &[u32],
        carried: &[(u32, SlotKind)],
    ) -> Option<(ObjPrograms, ObjGuard, Vec<Arc<CtorKvSiteMemo>>)> {
        // Read before the latches are asked (`crate::spec_gate`'s contract).
        let spec_epoch = crate::spec_gate::snapshot_epoch();
        let mut virts: Vec<ObjVirt> = Vec::new();
        let mut memos = Vec::new();
        for &ip in sites {
            let Some((spec, slot)) = ctor_site(code, ip as usize) else {
                continue;
            };
            if virts.iter().any(|v| v.slot == slot) {
                return None;
            }
            let (virt, memo) = self.loop_obj_virt(code, ip as usize, spec, slot, spec_epoch)?;
            virts.push(virt);
            memos.push(memo);
        }
        // `$x := nqp::create(C)` objects (ADR-9291 K3), after the
        // constructions so that `memos` keeps their positions.
        let (nqp_lanes, nqp_virts) = self.loop_nqp_virts(code, sites, carried)?;
        virts.extend(nqp_lanes);
        let inlines = self.loop_obj_inlines(code, sites, carried, &virts)?;
        let calls = self.loop_obj_calls(code, sites, &virts, spec_epoch)?;
        let writes = self.nqp_attr_writes(code, sites, carried, &virts)?;
        let hash_slots = self.loop_nqp_hashes(code, sites, carried)?;
        let guard = ObjGuard {
            method_generation: self.types.registry().method_generation,
            write_generation: self.types.registry_write_generation(),
            spec_epoch,
        };
        let objs = ObjPrograms {
            inlines: inlines.into(),
            virts: virts.into(),
            calls: calls.into(),
            writes: writes.into(),
            nqp_virts: nqp_virts.into(),
            hash_slots: hash_slots.into(),
        };
        Some((objs, guard, memos))
    }

    /// The construction at `call_ip` (`spec`, declaring `slot`) as a
    /// scalar-replaced object, when the site answers it with the direct
    /// construction now (ADR-22416 D2).
    // Cost: O(a + m), a = arguments, m = method-table rows.
    fn loop_obj_virt(
        &mut self,
        code: &CompiledCode,
        call_ip: usize,
        spec: &NamedArgsSpec,
        slot: u32,
        spec_epoch: u64,
    ) -> Option<(ObjVirt, Arc<CtorKvSiteMemo>)> {
        // The gates the site's construction lane asks before its memo
        // (`try_named_ctor_with_variables`), and no `DESTROY` anywhere: the
        // number of instances built must not be observable.
        if self.caches.ctor_lane.is_empty()
            || self.accessor_ref().get()
            || self.types.registry_has_destroy_methods()
        {
            return None;
        }
        let (bare_ip, name_idx) = ctor_bare(code, call_ip, slot)?;
        if !self.push_bare_word_memo_hit(code, name_idx) {
            return None;
        }
        let class_sym = self.stack.pop()?.package_symbol()?;
        let memo = self.caches.native_ctor_plan_cache.kv_site_hit(
            super::vm_method_site_ic::site_key(code, call_ip),
            class_sym,
            &spec.keys,
            self.types.registry_write_generation(),
            spec_epoch,
        )?;
        let attrs = memo.direct.clone().filter(|_| memo.lazy_ok)?;
        // The layout the direct construction builds, as the site's previous
        // object has it.
        let sample = self.locals.get(slot as usize)?;
        if sample.plain_instance_class() != Some(class_sym) {
            return None;
        }
        let ValueView::Instance { attributes, .. } = sample.view() else {
            return None;
        };
        let layout = attributes.peek(|map| {
            (!map.has_undeclared())
                .then(|| map.layout().map(|l| l.id()))
                .flatten()
        })?;
        let virt = ObjVirt {
            bare_ip: bare_ip as u32,
            call_ip: call_ip as u32,
            slot,
            layout,
            attrs,
            class: class_sym,
        };
        Some((virt, memo))
    }

    /// Store each scalar-replaced declaration of `info` as the generic
    /// path leaves it after the last iteration: an object built from its
    /// lane words (`words`, in `virt_decls` order) as its site builds it
    /// (ADR-22416 D6).
    // Cost: O(v * (a + n)), v = such declarations, a = lanes, n = attributes.
    pub(super) fn loop_virt_writeback(
        &mut self,
        code: &CompiledCode,
        info: &crate::opcode::kernel_slot::LoopKernelInfo,
        memos: &[Arc<CtorKvSiteMemo>],
        words: &[u64],
    ) -> Result<(), RuntimeError> {
        let mut word = 0;
        for (decl_ip, slot, kinds) in info.virt_decls.iter() {
            let Some(lanes) = words.get(word..word + kinds.len()) else {
                break;
            };
            word += kinds.len();
            // The direct construction takes every `Int` and `Num`, so this
            // always builds one; were it to refuse, the declaration would
            // keep the object it held at entry, which nothing reads.
            let Some(obj) = loop_virt_materialize(&info.objs, memos, *slot, kinds, lanes) else {
                continue;
            };
            self.exec_set_var_dynamic_op(code, &code.ops[*decl_ip as usize]);
            self.stack.push(obj);
            self.explicit_initializer_context().set(true);
            self.vardecl_context().set(true);
            self.decl_typechecked_context().set(false);
            self.exec_set_local_op(code, *slot)?;
            self.publish_state_local(code, *slot);
        }
        Ok(())
    }
}

/// The object of the scalar-replaced `slot`, built from its lane words
/// (`kinds`) as its site builds it. `None` when the construction refuses
/// a value.
// Cost: O(a + n), a = lanes, n = attributes.
fn loop_virt_materialize(
    objs: &ObjPrograms,
    memos: &[Arc<CtorKvSiteMemo>],
    slot: u32,
    kinds: &[SlotKind],
    lanes: &[u64],
) -> Option<Value> {
    let memo = memos.get(objs.virts.iter().position(|v| v.slot == slot)?)?;
    let values: Vec<Value> = kinds
        .iter()
        .zip(lanes)
        .map(|(k, &w)| match k {
            SlotKind::Num => Value::num(f64::from_bits(w)),
            _ => Value::int(w as i64),
        })
        .collect();
    crate::runtime::Interpreter::run_ctor_kernel_direct(
        memo.class,
        &memo.plan,
        &memo.kernel,
        memo.direct.as_deref()?,
        &values,
    )
}

impl Walk<'_> {
    /// Type an inlined call, or a scalar-replaced construction's class or
    /// `.new`, at `i`: the ip after it, or `Some(None)` when `i` is none of
    /// these. `None` declines.
    // Cost: O(s + k), s = object sites, k = the inlined program's ops.
    pub(super) fn obj_step(
        &mut self,
        i: usize,
        stack: &mut Vec<K>,
        pending: Option<u32>,
        incoming: &BTreeMap<usize, Vec<K>>,
    ) -> Option<Option<usize>> {
        let objs = self.objs;
        if let Some(inline) = objs.inlines.iter().find(|o| o.ip as usize == i) {
            // Its whole borrowed shape, which no jump may enter, pushes its
            // result.
            let call_ip = inline.call_ip as usize;
            if incoming.range(i + 1..=call_ip).next().is_some()
                || !self.nqp_read_ok(&inline.ops)
                || !self.nqp_virt_read_ok(i, &inline.ops)
            {
                return None;
            }
            // A scalar-replaced operand holds this iteration's object, and
            // each read of it finds a lane of the kind the program was
            // resolved with.
            // An nqp attribute read has no borrowed shape; its receiver is
            // a carried object, never a scalar-replaced one (ADR-9291 K1).
            if let Some(shape) = self.code.borrow_call_site(i) {
                if shape
                    .slots()
                    .iter()
                    .any(|s| objs.virt_of(*s).is_some() && !self.live.contains(s))
                {
                    return None;
                }
            } else if super::vm_loop_kernel_nqp_attr::nqp_obj_site(self.code, i).is_none() {
                return None;
            }
            for op in inline.ops.iter() {
                if let InlineOp::Read {
                    slot, attr, num, ..
                } = *op
                    && let Some(v) = objs.virt_of(slot)
                {
                    let lane = v.attrs.iter().position(|&a| a == attr)?;
                    let kind = *self.t.virt_lanes.get(&slot)?.get(lane)?;
                    if (kind == SlotKind::Num) != num {
                        return None;
                    }
                }
            }
            // A `Str` result is a lane (ADR-22513 D3).
            if inline.result == SlotKind::Str {
                let lane = self.strv_inline(i, inline, stack)?;
                stack.push(K::StrVal(lane));
            } else {
                stack.push(K::of(inline.result));
            }
            return Some(Some(call_ip + 1));
        }
        if let Some(v) = objs.virts.iter().position(|v| v.bare_ip as usize == i) {
            if pending != Some(objs.virts[v].slot) {
                return None;
            }
            stack.push(K::Ctor(v as u32));
            return Some(Some(i + 1));
        }
        if let Some(v) = objs.virts.iter().position(|v| v.call_ip as usize == i) {
            let virt = &objs.virts[v];
            let args = stack.split_off(stack.len().checked_sub(virt.attrs.len())?);
            if stack.pop()? != K::Ctor(v as u32) {
                return None;
            }
            let kinds = args
                .iter()
                .map(|k| k.slot_kind())
                .collect::<Option<Vec<_>>>()?;
            if self
                .t
                .virt_lanes
                .insert(virt.slot, kinds.clone())
                .is_some_and(|old| old != kinds)
            {
                return None;
            }
            stack.push(K::Virt(v as u32));
            return Some(Some(i + 1));
        }
        Some(None)
    }

    /// The `SetLocalDecl` of `slot`: `true` when it stores a scalar-replaced
    /// object (consumed here; a body-level declaration moves to
    /// `virt_decls`), `false` for an ordinary store. `None` declines.
    // Cost: O(d), d = declarations.
    pub(super) fn virt_store(&mut self, slot: u32, stack: &mut Vec<K>) -> Option<bool> {
        let Some(K::Virt(v)) = stack.last().copied() else {
            return Some(false);
        };
        if self.objs.virts.get(v as usize)?.slot != slot {
            return None;
        }
        stack.pop();
        if self
            .t
            .slot_kind
            .insert(slot, SlotKind::Obj)
            .is_some_and(|old| old != SlotKind::Obj)
        {
            return None;
        }
        self.live.push(slot);
        if let Some(k) = self.t.decls.iter().position(|d| d.1 == slot) {
            let decl = self.t.decls.remove(k);
            self.t.virt_decls.push(decl);
        }
        Some(true)
    }
}

impl Em<'_, '_> {
    /// Emit an inlined call, or a scalar-replaced construction's class,
    /// `.new` or store, at `i`: the ip after it, or `Some(None)` when `i` is
    /// none of these.
    // Cost: O(k) instructions, k = the inlined program's ops or the lanes.
    pub(super) fn obj_emit(
        &mut self,
        i: usize,
        stack: &mut Vec<(ClValue, K)>,
    ) -> Option<Option<usize>> {
        if let Some(k) = self.objs.inlines.iter().position(|o| o.ip as usize == i) {
            let inline = self.objs.inlines[k].clone();
            stack.push(self.obj_inline(&inline)?);
            return Some(Some(inline.call_ip as usize + 1));
        }
        if let Some(v) = self.objs.virts.iter().position(|v| v.bare_ip as usize == i) {
            let placeholder = self.b.ins().iconst(types::I64, 0);
            stack.push((placeholder, K::Ctor(v as u32)));
            return Some(Some(i + 1));
        }
        if let Some(v) = self.objs.virts.iter().position(|v| v.call_ip as usize == i) {
            let (slot, n) = (self.objs.virts[v].slot, self.objs.virts[v].attrs.len());
            let args = stack.split_off(stack.len().checked_sub(n)?);
            stack.pop()?;
            let lanes = self.virt_vars.get(&slot)?.clone();
            for (&(var, _), (value, _)) in lanes.iter().zip(args) {
                self.b.def_var(var, value);
            }
            let placeholder = self.b.ins().iconst(types::I64, 0);
            stack.push((placeholder, K::Virt(v as u32)));
            return Some(Some(i + 1));
        }
        if matches!(self.code.ops[i], OpCode::SetLocalDecl { .. })
            && matches!(stack.last(), Some((_, K::Virt(_))))
        {
            // The lanes already hold the object.
            stack.pop();
            return Some(Some(i + 1));
        }
        Some(None)
    }

    /// The lane of the scalar-replaced `slot` that holds layout slot `attr`.
    // Cost: O(a), a = lanes.
    pub(super) fn virt_lane(&mut self, slot: u32, attr: u32) -> Option<(ClValue, K)> {
        let lane = self
            .objs
            .virt_of(slot)?
            .attrs
            .iter()
            .position(|&a| a == attr)?;
        let (var, k) = *self.virt_vars.get(&slot)?.get(lane)?;
        Some((self.b.use_var(var), k))
    }
}
