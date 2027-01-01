//! Loop kernels: the region shape and its typing pass (ADR-19288 D5).
//!
//! A loop kernel's region is a counted `for` over an int `Range` (its body), or
//! a `while` (its condition, then its body). The typing pass
//! (`vm_loop_kernel_typing`) walks the region once with the kinds its carried
//! slots hold at entry and decides, by a closed op list, whether every value is
//! a machine `Int` or `Num` (or a comparison result). An op not matched declines
//! the loop, or the branch it is in (`vm_loop_kernel_branch`), so a new opcode
//! can only make loop kernels rarer.
//!
//! The region may branch forward only, inside one segment (a jump to a
//! segment's end is allowed: that is how `&&`/`||` reach a `while`
//! condition's result). A value may sit on the stack across such a join; its
//! kind must agree on every edge.

use super::vm_loop_kernel_branch::{BailPoints, BranchWalk};
use super::vm_loop_kernel_decl::{
    UNASSIGNED_DECL_LEN, kernel_type, typed_carried, unassigned_decl,
};
use super::*;
use crate::opcode::kernel_slot::{ElemSlot, SlotKind};

pub(super) use super::vm_loop_kernel_k::{K, k_is_pending};

/// Which loop the region belongs to.
#[derive(Debug, Clone, Copy)]
pub(super) enum LoopShape {
    /// `for $lo..$hi` / `for ^$n`: the body ops `[body.0, body.1)`, run with
    /// the loop variable set to each integer.
    ///
    /// With a `list` other than `ListKind::No`, the loop runs over a
    /// materialized list instead (`for %h.values { ... }`,
    /// `for $line.split(' ') -> $w { ... }`): the counter is the item's index,
    /// from the start index to the list's length (exclusive), and the loop
    /// variable is a slot holding the item at that index (see `ListKind`).
    Range {
        body: (usize, usize),
        var: LoopVar,
        list: ListKind,
    },
    /// `while COND { BODY }`: the condition ops `[cond.0, cond.1)` leave one
    /// value, then the body ops `[cond.1, body_end)` run.
    While {
        cond: (usize, usize),
        body_end: usize,
    },
}

/// What a list loop iterates (`LoopShape::Range::list`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ListKind {
    /// A counted loop over an `Int` range.
    No,
    /// Plain `Int`s, copied into the `LoopCtx::list` buffer: the loop
    /// variable is a machine `Int`.
    Int,
    /// Plain `Str`s, read in place through `LoopCtx::items`: the loop variable
    /// is the item's index (`K::StrItem`), which only a hash element's
    /// increment consumes, through a helper that reads the item.
    Str,
}

/// How a `for` body reads its loop variable.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum LoopVar {
    /// `-> $i`: the parameter's slot.
    Slot(u32),
    /// The topic, read by name (`GetGlobal("_")`): mainline has no `$_` slot.
    Topic,
}

impl LoopShape {
    /// The region's segments `(start, end, values left at the end)`.
    pub(super) fn segments(&self) -> Vec<(usize, usize, usize)> {
        match *self {
            LoopShape::Range { body, .. } => vec![(body.0, body.1, 0)],
            LoopShape::While { cond, body_end } => {
                vec![(cond.0, cond.1, 1), (cond.1, body_end, 0)]
            }
        }
    }

    pub(super) fn loop_var(&self) -> Option<LoopVar> {
        match *self {
            LoopShape::Range { var, .. } => Some(var),
            LoopShape::While { .. } => None,
        }
    }
}

/// What a read element slot holds, settled at kernel entry.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ElemShape {
    /// `@a[$i]`: an array of plain `Int`/`Num` elements.
    Array,
    /// `@g[$i][$j]`: an array of plain arrays.
    Grid,
    /// `%h{$i}`: a hash keyed by the decimal strings of `Int`s.
    Hash,
    /// `@a[$i]` on an array the region also stores (`ElemSlot::live`): read
    /// through its stored node, with no view.
    Live,
}

/// A read element slot: its local, shape and element kind.
pub(super) type ElemRead = (u32, ElemShape, SlotKind);

/// The variant-key code of a carried slot's kind.
pub(super) fn carried_code(k: SlotKind) -> u8 {
    // `StrLen` is clear of the element codes (2..) and the list markers.
    match k {
        SlotKind::StrLen => u8::MAX - 2,
        // Clear of the element codes and the list markers too.
        SlotKind::Obj => u8::MAX - 3,
        SlotKind::Str => u8::MAX - 4,
        SlotKind::Val => u8::MAX - 5,
        _ => k as u8,
    }
}

/// The variant-key code of a read element slot's shape and kind.
pub(super) fn elem_code(shape: ElemShape, k: SlotKind) -> u8 {
    2 + 2 * shape as u8 + k as u8
}

/// Whether constant `idx` is a `Str` (the prefix of a `"key-$i"` key).
// Cost: O(1).
pub(super) fn str_const(code: &CompiledCode, idx: u32) -> bool {
    matches!(
        code.constants.get(idx as usize).map(Value::view),
        Some(ValueView::Str(_))
    )
}

/// A numeric constant operand.
/// The parts of a plain `Rat` constant a kernel may hold (ADR-22521 D1): a
/// positive denominator, and `Rat` kernels not switched off.
pub(super) fn rat_const(code: &CompiledCode, idx: u32) -> Option<(i64, i64)> {
    match code.constants.get(idx as usize)?.view() {
        ValueView::Rat(n, d) if d > 0 && super::vm_loop_kernel_rat::rat_enabled() => Some((n, d)),
        _ => None,
    }
}

pub(super) fn num_const(code: &CompiledCode, idx: u32) -> Option<(K, i64, f64)> {
    match code.constants.get(idx as usize)?.view() {
        ValueView::Int(n) => Some((K::Int, n, 0.0)),
        ValueView::Num(f) => Some((K::Num, 0, f)),
        _ => None,
    }
}

/// Whether `op` declares a plain non-dynamic `my` scalar with a slot.
pub(super) fn plain_decl(op: &OpCode) -> Option<u32> {
    match op {
        OpCode::SetVarDynamic {
            dynamic: false,
            local_slot: Some(slot),
            reset: crate::opcode::DeclReset::Fresh | crate::opcode::DeclReset::SeedIfUnbound,
            type_follows: _,
            bind_declaration: false,
            shadows_by_name: false,
            ..
        } => Some(*slot),
        _ => None,
    }
}

/// Whether `name_idx` names the topic.
pub(super) fn is_topic(code: &CompiledCode, name_idx: u32) -> bool {
    matches!(code.constants.get(name_idx as usize).map(|v| v.view()), Some(ValueView::Str(s)) if &**s == "_")
}

/// Whether an int-range `for`'s spec is one a kernel can serve: one plain
/// readonly scalar parameter (or the topic), nothing the driver must do per
/// iteration beyond binding it.
pub(super) fn plain_range_spec(spec: &crate::opcode::ForLoopSpec) -> bool {
    !(spec.collect
        || spec.threaded
        || spec.is_rw
        || spec.kv_mode
        || spec.arity != 1
        || spec.chunk_local.is_some()
        || spec.source_container_local.is_some()
        || spec.block_callable_local.is_some()
        || spec.body_declares_routines
        || spec
            .param_type_constraint
            .as_deref()
            .is_some_and(|t| !matches!(t, "int" | "Int"))
        || !spec.multi_param_names.is_empty()
        || !spec.source_var_names.is_empty()
        || spec.fatal_items
        || spec.values_mode
        || spec.param_sigilless
        || spec.param_raw
        || spec.do_writeback)
}

/// A counted loop nested in a region: `MakeRange`/`MakeRangeExcl` at `i`,
/// then a `ForLoop` over it with a named parameter. Returns its
/// inclusivity, its parameter's slot, its body `[start, end)` and the index
/// after it (past its `RestoreForParam`).
pub(super) fn nested_range(
    code: &CompiledCode,
    i: usize,
) -> Option<(bool, u32, usize, usize, usize)> {
    let inclusive = match code.ops.get(i)? {
        OpCode::MakeRange => true,
        OpCode::MakeRangeExcl => false,
        _ => return None,
    };
    let OpCode::ForLoop(spec) = code.ops.get(i + 1)? else {
        return None;
    };
    if !plain_range_spec(spec) || spec.param_idx.is_none() {
        return None;
    }
    let var = spec.param_local?;
    let end = spec.body_end as usize;
    let resume = if matches!(code.ops.get(end), Some(OpCode::RestoreForParam)) {
        end + 1
    } else {
        end
    };
    Some((inclusive, var, i + 2, end, resume))
}

/// A `while` nested in a region at `i`: its condition `[start, end)` and the
/// end of its body.
pub(super) fn nested_while(code: &CompiledCode, i: usize) -> Option<(usize, usize, usize)> {
    match code.ops.get(i)? {
        OpCode::WhileLoop {
            cond_end,
            body_end,
            collect: false,
            isolate_topic: false,
            ..
        }
        | OpCode::CStyleLoop {
            cond_end,
            body_end,
            collect: false,
            label: None,
            ..
        } => Some((i + 1, *cond_end as usize, *body_end as usize)),
        _ => None,
    }
}

/// Whether `op` is a `.Num` call with no arguments (`$i.Num`): a kernel turns
/// an Int into a Num, or keeps a Num, once the method lane vouches at entry
/// that the call reaches the built-in method.
/// Which built-in 0-arg numeric method a [`num_method_call`] site calls.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum NumMethod {
    /// `.Num`: the receiver as a machine `num`.
    Num,
    /// `.sqrt`: the receiver as a machine `num`, then its square root, as
    /// `Int.sqrt`/`Num.sqrt` compute it (`sqrt_real`).
    Sqrt,
    /// `.numerator` of a `Rat` (ADR-22521 D2).
    Numerator,
    /// `.denominator` of a `Rat`.
    Denominator,
}

impl NumMethod {
    /// What the built-in method answers for `x`, the receiver as a `num`.
    // Cost: O(1).
    pub(super) fn apply(self, x: f64) -> f64 {
        match self {
            NumMethod::Num | NumMethod::Numerator | NumMethod::Denominator => x,
            NumMethod::Sqrt => x.sqrt(),
        }
    }

    /// Whether this reads a `Rat`'s part (an `Int`) rather than a `num`.
    pub(super) fn rat_part(self) -> bool {
        matches!(self, NumMethod::Numerator | NumMethod::Denominator)
    }
}

pub(super) fn num_method_call(
    code: &CompiledCode,
    op: &OpCode,
) -> Option<(u32, Option<u32>, NumMethod)> {
    let (name_idx, target) = match op {
        OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_name_idx,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            ..
        } => (*name_idx, Some(*target_name_idx)),
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } => (*name_idx, None),
        _ => return None,
    };
    let method = match code.constants.get(name_idx as usize).map(|v| v.view()) {
        Some(ValueView::Str(s)) if &**s == "Num" => NumMethod::Num,
        // In 6.e the root of a negative number is a `Complex`.
        Some(ValueView::Str(s))
            if &**s == "sqrt" && !crate::builtins::math_prim::negative_domain_is_complex() =>
        {
            NumMethod::Sqrt
        }
        Some(ValueView::Str(s)) if &**s == "numerator" => NumMethod::Numerator,
        Some(ValueView::Str(s)) if &**s == "denominator" => NumMethod::Denominator,
        _ => return None,
    };
    Some((name_idx, target, method))
}

/// The largest constant exponent `**` takes in a kernel: the method
/// kernel's bound (`vm_method_kernel`'s `MAX_INT_POW`).
pub(super) const MAX_INT_POW: i64 = 30;

/// The exponent of the `Pow` at `code.ops[ip]` when its right operand is the
/// `LoadConst` of an `Int` in `0..=MAX_INT_POW` right before it.
// Cost: O(1).
pub(super) fn pow_const_exponent(code: &CompiledCode, ip: usize) -> Option<u32> {
    let OpCode::LoadConst(c) = code.ops.get(ip.checked_sub(1)?)? else {
        return None;
    };
    match code.constants.get(*c as usize)?.view() {
        ValueView::Int(k) if (0..=MAX_INT_POW).contains(&k) => Some(k as u32),
        _ => None,
    }
}

/// Whether every array the region both reads and stores (`ElemSlot::live`)
/// is stored by exactly one `@a[$i] = v`, as the region's last op that does
/// anything: only sinks follow it. A kernel iteration bails only before that
/// store then, and the generic rerun of a bailed iteration reads the array
/// as the iteration found it. The region has one segment (no nested loop
/// whose body would run the store more than once per iteration), never
/// pushes onto such an array, and never takes its `.elems` (both read a
/// view, which a live array has none of).
// Cost: O(n), n = ops in the region.
fn live_stores_end(code: &CompiledCode, shape: &LoopShape, elems: &[ElemSlot]) -> bool {
    let segments = shape.segments();
    let [(start, end, _)] = segments.as_slice() else {
        return false;
    };
    let Some(ops) = code.ops.get(*start..*end) else {
        return false;
    };
    let live = |s: u32| elems.iter().any(|e| e.live && e.slot == s);
    let mut store_at = None;
    for (k, op) in ops.iter().enumerate() {
        match op {
            OpCode::IndexAssignLocal {
                slot,
                is_positional: true,
                ..
            } if live(*slot) => {
                if store_at.is_some() {
                    return false;
                }
                store_at = Some(k);
            }
            OpCode::ArrayPush {
                target_slot: Some(slot),
                ..
            } if live(*slot) => return false,
            OpCode::ForLoop(_) | OpCode::WhileLoop { .. } => return false,
            _ => {
                if super::vm_loop_kernel_elems::elems_call(code, start + k).is_some_and(live) {
                    return false;
                }
            }
        }
    }
    let Some(at) = store_at else {
        return false;
    };
    ops[at + 1..].iter().all(|op| {
        matches!(
            op,
            OpCode::SinkPopAssign | OpCode::SinkPop(..) | OpCode::Pop | OpCode::RestoreForParam
        )
    })
}

/// What `carried_slots` finds: the carried slots, the element slots, the
/// object sites, the value slots (ADR-9291 D9) and the alias binds
/// (`vm_loop_kernel_bind::alias_binds`).
pub(super) type CarriedRegion = (Vec<u32>, Vec<ElemSlot>, Vec<u32>, Vec<u32>, Vec<(u32, u32)>);

/// Scan the region ([`scan_region`]), and again for each branch it cannot
/// run, which becomes a bail point (ADR-18034 D4).
// Cost: O(n * b), n = ops in the region, b = bail points (at most
// `MAX_BAIL_POINTS`).
pub(super) fn carried_slots(
    code: &CompiledCode,
    shape: &LoopShape,
) -> Option<(CarriedRegion, BailPoints)> {
    if shape.condition_may_skip_a_declaration(code) {
        return None;
    }
    let mut bails = BailPoints::default();
    loop {
        let mut walk = BranchWalk::new(&bails);
        match scan_region(code, shape, &mut walk) {
            Some(region) => return Some((region, bails)),
            None => {
                let found = walk.found?;
                bails.add(found)?;
            }
        }
    }
}

/// The slots a region reads or writes that it does not declare and that are
/// not its loop variable: the frame state the kernel carries in and out.
/// `None` when the region contains an op no loop kernel admits; `walk.found`
/// is then the branch to bail in, if a jump goes around the op. Also returns the array locals whose elements the region
/// reads or stores (`kernel_elem_slot_ok`); a local both read and stored
/// declines, so a replayed iteration never reads its own earlier store.
// Cost: O(n), n = ops in the region.
fn scan_region(
    code: &CompiledCode,
    shape: &LoopShape,
    walk: &mut BranchWalk<'_>,
) -> Option<CarriedRegion> {
    let mut elems: Vec<ElemSlot> = Vec::new();
    let mut elem = |slot: u32, name_idx: u32, store: bool, hash: bool| -> Option<()> {
        match elems.iter_mut().find(|e| e.slot == slot) {
            Some(e) if e.hash != hash => None,
            // An array both read and stored: live, if `live_stores_end`
            // admits it once the region is scanned.
            Some(e) if e.store != store => {
                if hash {
                    return None;
                }
                e.live = true;
                e.store = true;
                if store {
                    e.name_idx = name_idx;
                }
                Some(())
            }
            Some(_) => Some(()),
            None => {
                elems.push(ElemSlot {
                    slot,
                    name_idx,
                    store,
                    live: false,
                    hash,
                });
                Some(())
            }
        }
    };
    let array_slot = |s: u32| super::vm_kernel_elem::kernel_elem_slot_ok(code, s);
    let hash_slot = |s: u32| super::vm_kernel_hash::kernel_hash_slot_ok(code, s);
    let mut declared = Vec::new();
    let mut ladder_slots: Vec<u32> = Vec::new();
    // Nested loops' parameters: readonly per-iteration bindings the kernel
    // owns, neither carried nor `my` declarations.
    let mut loop_vars = Vec::new();
    let mut used = Vec::new();
    // Slots the region writes. A slot it only reads keeps its word through
    // the run, so the exit writeback (which skips an unchanged word) never
    // stores into it, and its constraint has nothing to check.
    let mut written = Vec::new();
    // The plain `GetLocal` reads, by ip: an alias bind's target may be read
    // only this way (`vm_loop_kernel_bind::alias_binds`).
    let mut plain_reads: Vec<(usize, u32)> = Vec::new();
    // A named element store next to a captured array's read: the rerun of a
    // bailed iteration would read what the first run stored.
    let (mut named_store, mut upvalue_index) = (false, false);
    // The receiver `GetLocal` of each borrowed call shape (ADR-22416): an
    // inlined call when its receiver holds an object, otherwise its ops are
    // typed one by one as before.
    let mut obj_sites = Vec::new();
    // The slots of the constructions above (`ctor_site`), in region order.
    let mut virt_slots: Vec<u32> = Vec::new();
    // `$t := @a` binds (ADR-9291 D7) and whether the region calls anything.
    let mut binds: Vec<(usize, u32, u32)> = Vec::new();
    let mut calls = false;
    // `next` / `last` (ADR-18034 D2).
    let mut leaves_early = false;
    // The targets of the stores of object-valued nqp results (ADR-9291 D9),
    // one entry per store.
    let mut val_stores: Vec<u32> = Vec::new();
    let mut val_receivers: Vec<u32> = Vec::new();
    for (start, end, _) in shape.segments() {
        let ops = code.ops.get(start..end)?;
        let mut k = 0;
        walk.segment(start, end);
        while let Some(op) = ops.get(k) {
            let i = start + k;
            if let Some(resume) = walk.at(code, i) {
                k = resume - start;
                continue;
            }
            k += 1;
            if code.borrow_call_sites().starts_at(i)
                && let Some(call) = code.borrow_call_site(i)
                && (call.call_ip as usize) < end
                && !call.slots().iter().any(|&s| array_slot(s) || hash_slot(s))
            {
                used.extend_from_slice(call.slots());
                obj_sites.push(i as u32);
                calls = true;
                k = call.call_ip as usize + 1 - start;
                continue;
            }
            // A constant-key `nqp::bindkey` / `existskey` / `atkey` (ADR-9291
            // K4): resolved at entry against the carried hash; its receiver
            // `GetLocal` is an ordinary read here.
            // The kill switch of ADR-9291 D7-D9: a region with one of their
            // ops declines.
            if !super::vm_loop_kernel_val::nqp_obj_enabled()
                && (super::vm_loop_kernel_val::val_unit(code, i).is_some()
                    || super::vm_loop_kernel_nqp_hash::nqp_hash_op(code, i).is_some()
                    || super::vm_loop_kernel_nqp_write::nqp_bind_site_conv(code, i).is_some()
                    || super::vm_loop_kernel_bind::bind_site(code, i).is_some())
            {
                return None;
            }
            // An object-valued nqp result stored straight into a scalar
            // (ADR-9291 D9/D10): skip to its `CheckReadOnly`, whose
            // `SetLocal` records the store. An `atkey`'s operands are typed
            // on their own (its unit starts at the op); a `getattr`'s
            // receiver is read live by the helper and kept out of `used`.
            if let Some(unit) = super::vm_loop_kernel_val::val_unit(code, i)
                && unit.producer != super::vm_loop_kernel_val::ValProducer::AtKey
            {
                if let Some(r) = unit.receiver {
                    val_receivers.push(r);
                }
                k = unit.op_ip + 1 - start;
                continue;
            }
            if super::vm_loop_kernel_nqp_hash::nqp_hash_op(code, i).is_some() {
                obj_sites.push(i as u32);
                continue;
            }
            // `nqp::add_i` / `sub_i` / `mul_i` over a hash read: typed only
            // in a region that has hash ops (`nqp_hash_step`).
            if super::vm_loop_kernel_nqp_hash::nqp_int_op(code, i).is_some() {
                continue;
            }
            // `nqp::bindattr_i` / `_n` (ADR-9291 K2): resolved at entry; its
            // receiver `GetLocal` is an ordinary read here.
            if super::vm_loop_kernel_nqp_write::nqp_bind_site_conv(code, i).is_some() {
                obj_sites.push(i as u32);
                continue;
            }
            // `$x := nqp::create(C)` (ADR-9291 K3): resolved at entry.
            if let Some((s, len)) = super::vm_loop_kernel_nqp_virt::nqp_create_site_len(code, i)
                && i + len <= end
                && !array_slot(s)
                && !hash_slot(s)
            {
                used.push(s);
                obj_sites.push(i as u32);
                k = i + len - start;
                continue;
            }
            // `nqp::getattr_i` / `_n` on a carried object (ADR-9291 K1).
            if let Some((s, call_ip)) = super::vm_loop_kernel_nqp_attr::nqp_obj_site(code, i)
                && call_ip < end
                && !array_slot(s)
                && !hash_slot(s)
            {
                used.push(s);
                obj_sites.push(i as u32);
                k = call_ip + 1 - start;
                continue;
            }
            // A bind's receiver under `nqp::decont`: a read of the local (the
            // typing pass takes the pair only for a carried object).
            if let Some((s, next)) = super::vm_loop_kernel_nqp_attr::nqp_receiver(code, i)
                && next == i + 2
                && next < end
                && !array_slot(s)
                && !hash_slot(s)
            {
                used.push(s);
                k = next - start;
                continue;
            }
            if num_method_call(code, op).is_some()
                || super::vm_kernel_strv_cmp::chars_call(code, op).is_some()
            {
                continue;
            }
            // `@a.elems` on a read array: its length from the element view.
            if let Some(s) =
                super::vm_loop_kernel_elems::elems_call(code, i).filter(|&s| array_slot(s))
                && i + 1 < end
            {
                elem(s, 0, false, false)?;
                k += 1;
                continue;
            }
            // `my $v = C.new(k => e, ...)`: a construction the typing pass
            // may scalar-replace (ADR-22416 D2); its class's `GetBareWord`
            // only feeds it.
            if let Some((_, slot)) = super::vm_loop_kernel_virt::ctor_site(code, i) {
                calls = true;
                virt_slots.push(slot);
                obj_sites.push(i as u32);
                continue;
            }
            // A call on such an object, or on what a call on one returned
            // (ADR-22539 D3): resolved at entry.
            if let Some((_, arity)) = super::vm_loop_kernel_call::plain_call(code, i)
                && let Some(r) = super::vm_loop_kernel_call::recv_producer(code, i, arity)
                && (matches!(code.ops[r], OpCode::GetLocal(s) if virt_slots.contains(&s))
                    || obj_sites.contains(&(r as u32)))
            {
                calls = true;
                obj_sites.push(i as u32);
                continue;
            }
            if let Some((t, s)) = super::vm_loop_kernel_bind::bind_site(code, i) {
                binds.push((i, t, s));
                // A `my $x := $u` statement is one bind (ADR-9291 D11).
                if let Some(len) = super::vm_loop_kernel_bind::decl_bind_len(code, i) {
                    k += len - 1;
                }
                continue;
            }
            // `my Int $m;` (ADR-18034 D1).
            if let Some((slot, ..)) = unassigned_decl(code, i)
                && i + UNASSIGNED_DECL_LEN <= end
            {
                declared.push(slot);
                k = i + UNASSIGNED_DECL_LEN - start;
                continue;
            }
            if matches!(op, OpCode::CallFunc { .. } | OpCode::CallOnCodeVar { .. }) {
                calls = true;
            }
            match op {
                OpCode::ForLoop(spec) if i > start && nested_range(code, i - 1).is_some() => {
                    loop_vars.push(spec.param_local?)
                }
                OpCode::MakeRange | OpCode::MakeRangeExcl if nested_range(code, i).is_some() => {}
                OpCode::WhileLoop { .. } | OpCode::CStyleLoop { .. }
                    if nested_while(code, i).is_some() => {}
                OpCode::NqpOp { id, arity: 2 }
                    if super::vm_loop_kernel_uniprop::uniprop_op(*id).is_some() => {}
                OpCode::GetBareWord(..)
                | OpCode::RestoreForParam
                | OpCode::Not
                | OpCode::LoadTrue
                | OpCode::ContainerizePair
                | OpCode::WrapVarRef { .. }
                | OpCode::CallFunc { .. }
                // `h(...)` through a frame `&h` slot (`vm_loop_kernel_code_var`).
                | OpCode::CallOnCodeVar {
                    local_slot: Some(_),
                    upvalue: None,
                    ..
                }
                // A captured variable's read: a helper call per iteration
                // (`vm_kernel_upvalue`), no slot carried.
                | OpCode::GetUpvalue { .. }
                | OpCode::GetLexFree {
                    kind: crate::opcode::LexFreeKind::Scalar,
                    ..
                } => {}
                OpCode::Last(None) | OpCode::Next(None) => leaves_early = true,
                OpCode::IndexUpvalue { .. } => upvalue_index = true,
                // `@name[$i] = $v` on a captured, thread-shared array: the
                // shared in-range store's helper (`vm_kernel_upvalue`).
                | OpCode::IndexAssignExprNamed {
                    is_positional: true,
                    index_first: true,
                    concat_append: false,
                    element_share: false,
                    ..
                } => named_store = true,
                OpCode::GetLocal(s) if array_slot(*s) => elem(*s, 0, false, false)?,
                OpCode::GetLocal(s) if hash_slot(*s) => elem(*s, 0, false, true)?,
                OpCode::IndexAssignLocal {
                    slot,
                    name_idx,
                    is_positional,
                    index_first: true,
                    concat_append: false,
                    element_share: false,
                    held_key: None,
                } if (*is_positional && array_slot(*slot))
                    || (!*is_positional && hash_slot(*slot)) =>
                {
                    elem(*slot, *name_idx, true, !*is_positional)?
                }
                OpCode::PreIncrementIndex(name_idx, Some(slot), false)
                | OpCode::PreDecrementIndex(name_idx, Some(slot), false)
                | OpCode::PostIncrementIndex(name_idx, Some(slot), false)
                | OpCode::PostDecrementIndex(name_idx, Some(slot), false)
                    if hash_slot(*slot) =>
                {
                    elem(*slot, *name_idx, true, true)?
                }
                // `@a[$i]++` and kin on a plain declared array: a store.
                OpCode::PreIncrementIndex(name_idx, Some(slot), true)
                | OpCode::PreDecrementIndex(name_idx, Some(slot), true)
                | OpCode::PostIncrementIndex(name_idx, Some(slot), true)
                | OpCode::PostDecrementIndex(name_idx, Some(slot), true)
                    if array_slot(*slot) =>
                {
                    elem(*slot, *name_idx, true, false)?
                }
                // `%h{$k}:delete` on a plain declared hash: a store.
                OpCode::DeleteIndexNamed(
                    name_idx,
                    Some(slot),
                    crate::opcode::SubscriptKind::Associative,
                ) if hash_slot(*slot) => elem(*slot, *name_idx, true, true)?,
                // `@a.push($v)` on a plain declared array: an append, a store
                // at the array's end.
                OpCode::ArrayPush {
                    target_name_idx,
                    target_slot: Some(slot),
                    value_source_idx: None,
                } if array_slot(*slot) => elem(*slot, *target_name_idx, true, false)?,
                OpCode::PreIncrement(_, Some(s))
                | OpCode::PreDecrement(_, Some(s))
                | OpCode::PostIncrement(_, Some(s))
                | OpCode::PostDecrement(_, Some(s)) => {
                    used.push(*s);
                    written.push(*s);
                }
                OpCode::GetLocal(s) => {
                    used.push(*s);
                    plain_reads.push((i, *s));
                }
                // `eq` / `ne` / `lt` / `gt` / `le` / `ge` of `Str` value slots
                // (ADR-22513 D2).
                OpCode::StrEqLocalConst { slot, .. } => used.push(*slot),
                OpCode::StrCmpLocals {
                    left,
                    right,
                    kind: 0..=5,
                } => used.extend([*left, *right]),
                OpCode::SetLocal(s) => {
                    if super::vm_loop_kernel_val::is_val_store(code, i) {
                        val_stores.push(*s);
                    }
                    used.push(*s);
                    written.push(*s);
                }
                OpCode::GetLocalMetaAssign { slot, .. } => {
                    used.push(*slot);
                    written.push(*slot);
                }
                // `$s ~= "lit"`: an append-only `Str` slot (`SlotKind::StrLen`).
                OpCode::ConcatAssignLocal(slot, _) => {
                    used.push(*slot);
                    written.push(*slot);
                }
                OpCode::SetVarDynamic { .. } if plain_decl(op).is_some() => {
                    declared.push(plain_decl(op)?)
                }
                // A flattened `given` ladder over an Int topic (ADR-22515 D3):
                // its topic slot is the ladder's own compiler slot, stored at
                // its entry and never typed, so it is neither carried nor a
                // user declaration.
                OpCode::GivenEnter {
                    slot,
                    tagged_source: false,
                    catch: None,
                    ..
                } => ladder_slots.push(*slot),
                OpCode::WhenTest {
                    slot,
                    matcher_kind: crate::opcode::WhenMatcherKind::Literal,
                    keep_falsy: false,
                } => used.push(*slot),
                OpCode::GivenLeave => {}
                // The hoisted form registers at the block's start what the
                // declaration registers again; no op of a kernel reads it.
                OpCode::SetVarTypeScoped { tc_idx, .. }
                | OpCode::SetVarTypeHoisted {
                    tc_idx,
                    scoped: true,
                    ..
                } if kernel_type(code, *tc_idx).is_some() => {}
                OpCode::TypeCheck(tc, ..) if kernel_type(code, *tc).is_some() => {}
                OpCode::SetLocalDecl { .. }
                | OpCode::LoadConst(_)
                | OpCode::Add
                | OpCode::Sub
                | OpCode::Mul
                | OpCode::Pow
                | OpCode::NativeIntArithmetic {
                    op: crate::opcode::CompoundBaseOp::Add
                        | crate::opcode::CompoundBaseOp::Sub
                        | crate::opcode::CompoundBaseOp::Mul
                        | crate::opcode::CompoundBaseOp::Pow,
                    unsigned: false,
                }
                | OpCode::IntDiv
                | OpCode::IntMod
                | OpCode::Mod
                | OpCode::BitAnd
                | OpCode::BitOr
                | OpCode::BitXor
                | OpCode::BitShiftRight
                | OpCode::Index { .. }
                | OpCode::StringConcat(2)
                | OpCode::StringConcat(3)
                // `~` over `Str` value lanes, constants and `Int`s (ADR-22513).
                | OpCode::Concat
                | OpCode::StrEq
                | OpCode::StrNe
                | OpCode::SinkPop(..)
                // A sunk method call (`@a.push($v);`, #22297): a kernel value
                // is never a Proxy, so it pops as `SinkPop`.
                | OpCode::SinkPopKeepProxy(..)
                // A sunk statement call (`nqp::bindattr_i(...);`): its value
                // is a kernel word, which has no user `sink`.
                | OpCode::SinkPopCall(_)
                | OpCode::SinkPopAssign
                | OpCode::NumLt
                | OpCode::NumLe
                | OpCode::NumGt
                | OpCode::NumGe
                | OpCode::NumEq
                | OpCode::NumNe
                | OpCode::Dup
                | OpCode::Pop
                | OpCode::Jump(_)
                | OpCode::JumpIfFalse(_)
                | OpCode::JumpIfTrue(_)
                | OpCode::CheckReadOnly(_)
                | OpCode::CheckReadOnlyModify(_)
                | OpCode::MarkArrayShareSource(_)
                // A sigilless `my \y = EXPR` (ADR-17376): the constant mark
                // only steers a container-ref store, never a machine word's,
                // and a lean term's mark writes nothing.
                | OpCode::MarkConstantContext => {}
                OpCode::SetTermMark { slot, .. } if code.lean_readonly_term_slot(*slot as usize) => {}
                OpCode::GetGlobal(n, _)
                    if is_topic(code, *n) && shape.loop_var() == Some(LoopVar::Topic) => {}
                _ => {
                    walk.unlisted(i);
                    return None;
                }
            }
        }
    }
    if named_store && upvalue_index {
        return None;
    }
    // A bind and a scalar-replaced construction stand for the last iteration's
    // when the run ends, so none of an iteration may be skipped.
    if leaves_early && !(binds.is_empty() && virt_slots.is_empty()) {
        return None;
    }
    let named: Vec<u32> = (used.iter().chain(&declared).chain(&loop_vars))
        .chain(&ladder_slots)
        .chain(&virt_slots)
        .copied()
        .chain(elems.iter().map(|e| e.slot))
        .chain(shape.loop_var().and_then(|v| match v {
            LoopVar::Slot(s) => Some(s),
            _ => None,
        }))
        .collect();
    // `my $y := $i` / `$y := $i` whose target the region only reads after
    // it (#22399): the target reads the source's lane, so it is neither
    // carried nor a use that keeps the bind from running once.
    let not_aliased: Vec<u32> = (declared.iter().chain(&loop_vars))
        .chain(&ladder_slots)
        .chain(&virt_slots)
        .copied()
        .chain(elems.iter().map(|e| e.slot))
        .collect();
    let aliases = super::vm_loop_kernel_bind::alias_binds(
        code,
        &shape.segments(),
        &binds,
        (&used, &plain_reads, &written),
        &not_aliased,
    );
    used.retain(|s| !aliases.iter().any(|a| a.0 == *s));
    let named: Vec<u32> = named
        .into_iter()
        .filter(|s| !aliases.iter().any(|a| a.0 == *s))
        .collect();
    if !super::vm_loop_kernel_bind::binds_admitted(code, &binds, calls, &named, &aliases) {
        return None;
    }
    if elems.iter().any(|e| e.live) && !live_stores_end(code, shape, &elems) {
        return None;
    }
    let var = match shape.loop_var() {
        Some(LoopVar::Slot(s)) => Some(s),
        _ => None,
    };
    let vals = super::vm_loop_kernel_val::val_slots(&val_stores, &used, &val_receivers, calls);
    let mut out: Vec<u32> = used
        .into_iter()
        .filter(|s| {
            !declared.contains(s)
                && !ladder_slots.contains(s)
                && !loop_vars.contains(s)
                && Some(*s) != var
        })
        .collect();
    out.sort_unstable();
    out.dedup();
    // A typed variable's store checks its constraint, which a kernel would
    // skip: only untyped slots are written, and those whose type a kernel slot
    // can hold (`typed_carried`), which keep their kind (an object's lane has
    // no kind to keep). A carried slot the
    // region only reads (an enclosing loop's parameter, whose constraint is
    // `Unrecorded`) is never stored into, so any constraint it has holds.
    // A carried `int` / `int64` slot is written too (#8819): the region
    // stores only the `Int` words its typing proved (`SetLocal` keeps a
    // slot's kind), any `i64` is in range for it, and its store's wrap is the
    // identity at that width. The narrow widths (`int8`, `uint`, ...) wrap
    // and stay `NonNative`.
    use crate::binding_desc::DeclaredConstraint;
    let writable = |s: &u32| {
        matches!(
            code.declared_constraint(*s as usize),
            DeclaredConstraint::Untyped | DeclaredConstraint::NativeInt
        ) || (typed_carried(code, *s).is_some() && !vals.contains(s))
    };
    if !out.iter().filter(|s| written.contains(s)).all(writable) {
        return None;
    }
    Some((out, elems, obj_sites, vals, aliases))
}
