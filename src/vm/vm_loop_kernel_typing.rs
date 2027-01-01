//! Loop kernels: the typing pass (ADR-19288 D5).
//!
//! `type_region` walks a loop region once with the kinds its carried slots
//! hold at entry and decides, op by op, that every value is a machine `Int` or
//! `Num` (or a comparison result). A counted `for` or a `while` nested in the
//! region is walked in place: it becomes a native loop inside the kernel, and a
//! bail inside it reruns the enclosing kernel iteration from its start.
//!
//! Joins are keyed by `(segment start, ip)`: a value may sit on the stack
//! across a forward jump inside one segment, and its kind must agree on every
//! edge.

use super::vm_loop_kernel_branch::{BailPoints, branch_of};
use super::vm_loop_kernel_decl::{
    UNASSIGNED_DECL_LEN, Unassigned, kernel_type, next_target, typed_carried, unassigned_decl,
};
use super::vm_loop_kernel_types::{
    ElemRead, ElemShape, K, LoopShape, LoopVar, is_topic, nested_range, nested_while, num_const,
    num_method_call, plain_decl,
};
use super::*;
use crate::opcode::kernel_slot::{FreeRead, ObjPrograms, SlotKind};
use std::collections::BTreeMap;

/// What the typing pass settled.
pub(super) struct Typed {
    /// The kind of every slot the region touches, by slot.
    pub(super) slot_kind: BTreeMap<u32, SlotKind>,
    /// The alias binds' `(target, source)` (`vm_loop_kernel_bind::alias_binds`):
    /// a read of the target is a read of the source's lane.
    pub(super) aliases: Vec<(u32, u32)>,
    /// Where the region bails into a branch it cannot run (ADR-18034 D4).
    pub(super) bails: BailPoints,
    /// The declarations `(SetVarDynamic ip, slot)` of the outermost body, in
    /// region order (a nested loop's declarations are not replayed: they are
    /// out of scope once the region ends).
    pub(super) decls: Vec<(u32, u32)>,
    /// The readonly checks of the region.
    pub(super) readonly_checks: Vec<(bool, u32)>,
    /// `.Num` call sites `(ip, receiver kind)`, vouched for at entry.
    pub(super) num_sites: Vec<(u32, SlotKind)>,
    /// `@a.elems` sites (the `GetLocal` ip), vouched for at entry.
    pub(super) elems_sites: Vec<u32>,
    /// Sub calls `(ip, arity)` in region order; each must reach a sub kernel
    /// (resolved at entry, ADR-19288 D3), and its index here is its slot in
    /// the kernel's callee table.
    pub(super) calls: Vec<(u32, u8)>,
    /// Every join `(segment start, ip)` with the stack kinds it is entered with
    /// (a jump target, and each segment's end).
    pub(super) joins: BTreeMap<(usize, usize), Vec<K>>,
    /// The region stores under a `"prefix$i"` key.
    pub(super) str_keys: bool,
    /// The region reads a captured array's element (`IndexUpvalue`).
    pub(super) upvalue_index_reads: bool,
    /// The name constants the region's by-name stores (`IndexAssignExprNamed`)
    /// write to, each once.
    pub(super) named_stores: Vec<u32>,
    /// The ips of the region's scalar `GetLexFree` reads.
    pub(super) lex_free_sites: Vec<u32>,
    /// The first `MAX_FREE_READS` free scalars the region reads, each once.
    pub(super) free_reads: Vec<FreeRead>,
    /// The inlined calls and scalar-replaced constructions the region was
    /// typed with (ADR-22416).
    pub(super) objs: ObjPrograms,
    /// The lane kinds of each scalar-replaced slot (ADR-22416 D2).
    pub(super) virt_lanes: BTreeMap<u32, Vec<SlotKind>>,
    /// The scalar-replaced declarations `(SetVarDynamic ip, slot)` of the
    /// outermost body, taken out of `decls`.
    pub(super) virt_decls: Vec<(u32, u32)>,
    /// The `Str` lanes of the region (ADR-22513).
    pub(super) strv: super::vm_loop_kernel_strv::StrvTyped,
    /// The lane kinds of each virtual temporary, by the index of the call in
    /// `ObjPrograms::calls` that builds it (ADR-22539 D1).
    pub(super) temp_lanes: BTreeMap<u32, Vec<SlotKind>>,
    /// The `ObjPrograms::writes` the region's binds use, in walk order
    /// (ADR-9291 K2).
    pub(super) nqp_written: Vec<u32>,
    /// The lanes of `nqp::create` objects bound so far in the iteration, as
    /// (slot, lane) (ADR-9291 K3).
    pub(super) nqp_virt_bound: Vec<(u32, usize)>,
    /// The type constants the region's declarations and typed carried slots
    /// rely on, and the types of its loops' parameters (ADR-18034 D1).
    pub(super) type_consts: Vec<u32>,
    pub(super) param_types: Vec<&'static str>,
    /// The constant-key hash ops (ADR-9291 K4).
    pub(super) hash: super::vm_loop_kernel_nqp_hash_emit::HashTyped,
}

impl Typed {
    /// Give the free scalar `read` a word of the run's table, if one is left.
    // Cost: O(1) (at most `MAX_FREE_READS` compares).
    fn note_free_read(&mut self, read: FreeRead) {
        if !self.free_reads.contains(&read)
            && self.free_reads.len() < super::vm_loop_kernel_free_read::MAX_FREE_READS
        {
            self.free_reads.push(read);
        }
    }
}

pub(super) struct Walk<'c> {
    pub(super) code: &'c CompiledCode,
    topic: bool,
    /// A `Str` list loop's variable slot (`ListKind::Str`): its reads are the
    /// item's index (`K::StrItem`).
    str_var: Option<u32>,
    pub(super) t: Typed,
    /// Loop variables: readable, never written.
    loop_vars: Vec<u32>,
    /// Declared slots, and those assigned so far in the current iteration.
    declared: Vec<u32>,
    pub(super) live: Vec<u32>,
    /// Nesting depth of the walk (0 = the kernel's own body).
    pub(super) depth: u32,
    /// The shape and element kind of each array or hash the region reads,
    /// settled at entry.
    elem_reads: &'c [ElemRead],
    /// The arrays and hashes the region stores into (`true` = a hash).
    elem_stores: &'c [(u32, bool)],
    /// The inlined calls and constructions, settled at entry (ADR-22416).
    pub(super) objs: &'c ObjPrograms,
    /// The stack height inside each open flattened `given` (ADR-22515 D3).
    givens: Vec<usize>,
    /// The `my Int $m;` variables not assigned yet, here and at the target of
    /// each jump `(segment start, target)` (ADR-18034 D1).
    unassigned: Unassigned,
    edges: BTreeMap<(usize, usize), Vec<u32>>,
    /// The op being typed, which is the one that declined when the walk does.
    at: Option<usize>,
}

impl Typed {
    /// The region relies on type constant `tc` naming the built-in type.
    // Cost: O(t), t = the region's type constants.
    fn note_type(&mut self, tc: u32) {
        if !self.type_consts.contains(&tc) {
            self.type_consts.push(tc);
        }
    }

    /// As [`Self::note_type`], for the type of a range loop's parameter.
    // Cost: O(1).
    pub(super) fn note_param(&mut self, spec: &crate::opcode::ForLoopSpec) {
        let name = match spec.param_type_constraint.as_deref() {
            Some("Int") => "Int",
            Some("int") => "int",
            _ => return,
        };
        if !self.param_types.contains(&name) {
            self.param_types.push(name);
        }
    }
}

impl Walk<'_> {
    /// Record what is unassigned on the jump to `to`.
    // Cost: O(d^2), d = `my Int $m;` declarations.
    fn edge_state(&mut self, start: usize, to: usize) {
        let state = self.edges.entry((start, to)).or_default();
        for s in self.unassigned.state() {
            if !state.contains(&s) {
                state.push(s);
            }
        }
    }

    fn readable(&self, s: u32) -> Option<SlotKind> {
        let s = self.t.aliases.iter().find(|a| a.0 == s).map_or(s, |a| a.1);
        let k = *self.t.slot_kind.get(&s)?;
        // A carried object is read only by an inlined call (ADR-22416 D3).
        if matches!(
            k,
            SlotKind::StrLen | SlotKind::Obj | SlotKind::Str | SlotKind::Val
        ) || (self.declared.contains(&s) && !self.live.contains(&s))
            || self.unassigned.contains(s)
        {
            return None;
        }
        Some(k)
    }

    /// Walk a segment of the loop whose op is at `ip`.
    // Cost: as `segment`.
    fn nested(&mut self, ip: usize, start: usize, end: usize, leaves: usize) -> Option<()> {
        let done = self.segment(start, end, leaves);
        if done.is_none() && self.at.is_none() {
            self.at = Some(ip);
        }
        done
    }

    /// Walk `[start, end)` leaving `leaves` values. `None` declines.
    fn segment(&mut self, start: usize, end: usize, leaves: usize) -> Option<()> {
        let mut stack: Vec<K> = Vec::new();
        let mut pending: Option<u32> = None;
        let mut open = true;
        let mut incoming: BTreeMap<usize, Vec<K>> = BTreeMap::new();
        let edge = |incoming: &mut BTreeMap<usize, Vec<K>>, t: usize, stack: &[K]| -> Option<()> {
            if t <= start || t > end || stack.iter().any(super::vm_loop_kernel_types::k_is_pending)
            {
                return None;
            }
            match incoming.get(&t) {
                Some(k) if k.as_slice() != stack => None,
                Some(_) => Some(()),
                None => {
                    incoming.insert(t, stack.to_vec());
                    Some(())
                }
            }
        };
        let mut i = start;
        loop {
            self.at = None;
            if let Some(k) = incoming.get(&i).cloned() {
                if open && stack != k {
                    return None;
                }
                let state = self.edges.remove(&(start, i)).unwrap_or_default();
                if open {
                    self.unassigned.join(&state);
                } else {
                    self.unassigned.restore(&state);
                }
                stack = k.clone();
                open = true;
                if i < end {
                    self.t.joins.insert((start, i), k);
                }
            }
            if i >= end {
                break;
            }
            if !open {
                i += 1;
                continue;
            }
            // A branch the kernel cannot run (ADR-18034 D4).
            if self.t.bails.contains(i) {
                open = false;
                i += 1;
                continue;
            }
            self.at = Some(i);
            // `my Int $m;`: the slot is live once every path assigned it.
            if let Some((slot, kind, tc)) = unassigned_decl(self.code, i) {
                if pending.is_some() || self.loop_vars.contains(&slot) {
                    return None;
                }
                if !self.declared.contains(&slot) {
                    if self.t.slot_kind.contains_key(&slot) {
                        return None;
                    }
                    self.declared.push(slot);
                    if self.depth == 0 {
                        self.t.decls.push((i as u32, slot));
                    }
                }
                if self
                    .t
                    .slot_kind
                    .insert(slot, kind)
                    .is_some_and(|k| k != kind)
                {
                    return None;
                }
                self.t.note_type(tc);
                self.live.push(slot);
                self.unassigned.declare(slot, i);
                i += UNASSIGNED_DECL_LEN;
                continue;
            }
            // A `my $x := $u` statement, run once per run with no stack
            // effect (ADR-9291 D11).
            if let Some(len) = super::vm_loop_kernel_bind::decl_bind_len(self.code, i) {
                i += len;
                continue;
            }
            // A store into a value slot (ADR-9291 D9).
            if let Some(next) = self.val_step(i, &mut stack)? {
                i = next;
                continue;
            }
            // A call on a virtual receiver (ADR-22539).
            if let Some(next) = self.call_step(i, &mut stack, &incoming)? {
                i = next;
                continue;
            }
            // A constant-key nqp hash op or its operands (ADR-9291 K4).
            if let Some(next) = self.nqp_hash_step(i, &mut stack)? {
                i = next;
                continue;
            }
            // A native attribute bind or its receiver (ADR-9291 K2).
            if let Some(next) = self.nqp_write_step(i, &mut stack)? {
                i = next;
                continue;
            }
            // An inlined call or a scalar-replaced construction (ADR-22416).
            if let Some(next) = self.obj_step(i, &mut stack, pending, &incoming)? {
                // Its operands are not looked up in `unassigned`.
                if self.unassigned.any() {
                    return None;
                }
                i = next;
                continue;
            }
            // A `Str` value read, `~` or store (ADR-22513).
            if let Some(next) = self.strv_step(i, &mut stack)? {
                i = next;
                continue;
            }
            let op = &self.code.ops[i];
            if let Some((_, _, method)) = num_method_call(self.code, op) {
                let k = stack.pop()?.slot_kind()?;
                // A `Rat` answers only its parts; its parts only a `Rat` does
                // (ADR-22521 D2).
                if method.rat_part() != (k == SlotKind::Rat) {
                    return None;
                }
                self.t.num_sites.push((i as u32, k));
                stack.push(if method.rat_part() { K::Int } else { K::Num });
                i += 1;
                continue;
            }
            // `@a.elems`: the length of a read array's view, an `Int`.
            if let Some(s) = super::vm_loop_kernel_elems::elems_call(self.code, i) {
                let &(_, shape, _) = self.elem_reads.iter().find(|e| e.0 == s)?;
                // `Live`: the read arrays of a run while other threads exist (an
                // array the region also stores has no `.elems`,
                // `live_stores_end`).
                if !matches!(shape, ElemShape::Array | ElemShape::Live) {
                    return None;
                }
                self.t.elems_sites.push(i as u32);
                stack.push(K::Int);
                i += 2;
                continue;
            }
            if let Some((_, var, body_start, body_end, resume)) = nested_range(self.code, i) {
                if stack.pop()? != K::Int || stack.pop()? != K::Int || pending.is_some() {
                    return None;
                }
                if self
                    .t
                    .slot_kind
                    .insert(var, SlotKind::Int)
                    .is_some_and(|k| k != SlotKind::Int)
                {
                    return None;
                }
                if let Some(OpCode::ForLoop(spec)) = self.code.ops.get(i + 1) {
                    self.t.note_param(spec);
                }
                self.loop_vars.push(var);
                // The body may not run at all: what it assigns counts only
                // inside it.
                let before = self.unassigned.state();
                self.depth += 1;
                self.nested(i, body_start, body_end, 0)?;
                self.depth -= 1;
                self.unassigned.restore(&before);
                i = resume;
                continue;
            }
            if let Some((cond_start, cond_end, body_end)) = nested_while(self.code, i) {
                if !stack.is_empty() || pending.is_some() {
                    return None;
                }
                let before = self.unassigned.state();
                self.depth += 1;
                self.nested(i, cond_start, cond_end, 1)?;
                self.nested(i, cond_end, body_end, 0)?;
                self.depth -= 1;
                self.unassigned.restore(&before);
                i = body_end;
                continue;
            }
            match op {
                OpCode::GetLocal(s) if self.str_var == Some(*s) => stack.push(K::StrItem),
                OpCode::GetLocal(s) if self.elem_reads.iter().any(|e| e.0 == *s) => {
                    stack.push(K::Arr(*s));
                }
                // `$s ~= $sep`: an append-only `Str` slot read only as the
                // text of another slot's append (`vm_kernel_str`, #19751).
                OpCode::GetLocal(s) if self.t.slot_kind.get(s) == Some(&SlotKind::StrLen) => {
                    stack.push(K::StrSlot(*s));
                }
                OpCode::GetLocal(s) | OpCode::GetLocalMetaAssign { slot: s, .. } => {
                    stack.push(K::of(self.readable(*s)?));
                }
                // A captured variable read per iteration through its cell
                // (`vm_kernel_upvalue`): an `Int`, or the helper declines.
                OpCode::GetUpvalue { index, .. } => {
                    self.t.note_free_read(FreeRead::Upvalue(*index));
                    stack.push(K::Int);
                }
                // A routine-nested sub's free scalar, read the same way
                // through the binding its slot holds.
                OpCode::GetLexFree {
                    slot,
                    kind: crate::opcode::LexFreeKind::Scalar,
                    ..
                } => {
                    self.t.lex_free_sites.push(i as u32);
                    self.t.note_free_read(FreeRead::LexFree(*slot));
                    stack.push(K::Int);
                }
                OpCode::IndexUpvalue { .. } => {
                    self.t.upvalue_index_reads = true;
                    (stack.pop()? == K::Int).then_some(())?;
                    stack.push(K::Int);
                }
                // A plain positional store, as `carried_slots` admitted it.
                OpCode::IndexAssignExprNamed { name_idx, .. } => {
                    if !self.t.named_stores.contains(name_idx) {
                        self.t.named_stores.push(*name_idx);
                    }
                    (stack.pop()? == K::Int && stack.pop()? == K::Int).then_some(())?;
                    stack.push(K::Int);
                }
                // `@a[$i]`: an Int index into a read array; the element is
                // the kind the entry settled (a different one declines there).
                // `@g[$i]` of a grid is a row, which only a second subscript
                // consumes; `%h{$i}` keys a hash by an Int.
                OpCode::Index { is_positional } => {
                    // A hash read takes a `"prefix$i"` key too.
                    let key = stack.pop()?;
                    let prefixed = matches!(key, K::IntKey(_));
                    if key != K::Int && !(prefixed && !*is_positional) {
                        return None;
                    }
                    if prefixed {
                        self.t.str_keys = true;
                    }
                    let (s, row) = match stack.pop()? {
                        K::Arr(s) => (s, false),
                        K::Row(s) => (s, true),
                        _ => return None,
                    };
                    let &(_, shape, k) = self.elem_reads.iter().find(|e| e.0 == s)?;
                    stack.push(match (shape, row, *is_positional) {
                        (ElemShape::Array | ElemShape::Live, false, true)
                        | (ElemShape::Hash, false, false) => K::of(k),
                        (ElemShape::Grid, false, true) if !prefixed => K::Row(s),
                        (ElemShape::Grid, true, true) if !prefixed => K::of(k),
                        _ => return None,
                    });
                }
                // `%h{$k}:delete` on a stored hash, its value only sunk.
                OpCode::DeleteIndexNamed(
                    _,
                    Some(slot),
                    crate::opcode::SubscriptKind::Associative,
                ) if self.elem_stores.contains(&(*slot, true)) => {
                    match stack.pop()? {
                        K::Int => {}
                        K::IntKey(_) => self.t.str_keys = true,
                        _ => return None,
                    }
                    stack.push(K::Sunk);
                }
                // `@a[$i] = v` / `%h{$i} = v`: the value stays on the stack.
                OpCode::IndexAssignLocal {
                    slot,
                    is_positional,
                    ..
                } if self.elem_stores.contains(&(*slot, !*is_positional)) => {
                    let v = stack.pop()?;
                    let key = stack.pop()?;
                    // A hash takes a `"prefix$i"` key or a `Str` list item too.
                    let hash_key = !*is_positional && matches!(key, K::IntKey(_) | K::StrItem);
                    let key_ok = key == K::Int || hash_key;
                    if !v.numeric() || !key_ok {
                        return None;
                    }
                    if matches!(key, K::IntKey(_)) {
                        self.t.str_keys = true;
                    }
                    stack.push(v);
                }
                // `%h{$k}++` and kin on a stored hash, keyed by a `Str` list
                // item or an Int: the old or new value is never read, only
                // sunk (`K::Sunk`).
                OpCode::PreIncrementIndex(_, Some(slot), false)
                | OpCode::PreDecrementIndex(_, Some(slot), false)
                | OpCode::PostIncrementIndex(_, Some(slot), false)
                | OpCode::PostDecrementIndex(_, Some(slot), false)
                    if self.elem_stores.contains(&(*slot, true)) =>
                {
                    match stack.pop()? {
                        K::StrItem | K::Int => stack.push(K::Sunk),
                        _ => return None,
                    }
                }
                // `@a[$i]++` and kin on a stored array: the value is only sunk.
                OpCode::PreIncrementIndex(_, Some(slot), true)
                | OpCode::PreDecrementIndex(_, Some(slot), true)
                | OpCode::PostIncrementIndex(_, Some(slot), true)
                | OpCode::PostDecrementIndex(_, Some(slot), true)
                    if self.elem_stores.contains(&(*slot, false)) =>
                {
                    (stack.pop()? == K::Int).then_some(())?;
                    stack.push(K::Sunk);
                }
                // `@a.push(v)`: the array it leaves is only ever sunk.
                OpCode::ArrayPush {
                    target_slot: Some(slot),
                    value_source_idx: None,
                    ..
                } if self.elem_stores.contains(&(*slot, false)) => {
                    if !stack.pop()?.numeric() {
                        return None;
                    }
                    stack.push(K::Sunk);
                }
                OpCode::SinkPop(..) | OpCode::SinkPopKeepProxy(..) | OpCode::SinkPopCall(_) => {
                    let k = stack.pop()?;
                    if k != K::Sunk && !k.numeric() {
                        return None;
                    }
                }
                // `"prefix$i"` / `"<$i>"`: `Str` constants around an `Int`,
                // only as a hash key or a `Str` slot's append.
                OpCode::StringConcat(n @ (2 | 3)) => {
                    let k = super::vm_kernel_str::interpolation_typed(&mut stack, *n)?;
                    stack.push(k);
                }
                OpCode::SinkPopAssign => {
                    stack.pop()?.slot_kind()?;
                }
                // `$i++` and kin on a carried or live Int: the readonly check
                // the op makes is made once at entry.
                OpCode::PreIncrement(n, Some(s))
                | OpCode::PreDecrement(n, Some(s))
                | OpCode::PostIncrement(n, Some(s))
                | OpCode::PostDecrement(n, Some(s)) => {
                    if self.readable(*s)? != SlotKind::Int || self.loop_vars.contains(s) {
                        return None;
                    }
                    self.t.readonly_checks.push((true, *n));
                    stack.push(K::Int);
                }
                OpCode::GetGlobal(n, _) if self.topic && is_topic(self.code, *n) => {
                    stack.push(K::Int)
                }
                OpCode::LoadConst(c) if super::vm_loop_kernel_types::str_const(self.code, *c) => {
                    stack.push(K::StrConst(*c))
                }
                OpCode::LoadConst(c)
                    if super::vm_loop_kernel_types::rat_const(self.code, *c).is_some() =>
                {
                    stack.push(K::Rat)
                }
                OpCode::LoadConst(c) => stack.push(num_const(self.code, *c)?.0),
                // `$x ** k` on an Int with a small constant exponent, as the
                // method kernel takes it (`KOp::PowConst`): checked
                // multiplication, whose overflow bails to the big-integer
                // path. The exponent must be the constant pushed right before
                // (no jump lands between them).
                OpCode::Pow => {
                    super::vm_loop_kernel_types::pow_const_exponent(self.code, i)?;
                    if incoming.contains_key(&i) || stack.pop()? != K::Int || stack.pop()? != K::Int
                    {
                        return None;
                    }
                    stack.push(K::Int);
                }
                // A `Rat` with an `Int` or a `Rat` is a `Rat` (ADR-22521 D2);
                // with a `Num` it is left to the generic path.
                OpCode::Add | OpCode::Sub | OpCode::Mul
                    if matches!(stack.last(), Some(K::Rat))
                        || matches!(stack.iter().rev().nth(1), Some(K::Rat)) =>
                {
                    let y = stack.pop()?;
                    let x = stack.pop()?;
                    if !x.rational() || !y.rational() {
                        return None;
                    }
                    stack.push(K::Rat);
                }
                OpCode::Add | OpCode::Sub | OpCode::Mul => {
                    let y = stack.pop()?;
                    let x = stack.pop()?;
                    if !x.numeric() || !y.numeric() {
                        return None;
                    }
                    stack.push(if (x, y) == (K::Int, K::Int) {
                        K::Int
                    } else {
                        K::Num
                    });
                }
                // `int` arithmetic (#8819): two Ints, wrapping at 64 bits as
                // `nqp_native::add_i` and kin do; the narrow and unsigned
                // widths are declined by the region scan.
                OpCode::NativeIntArithmetic { op, .. } => {
                    if matches!(op, crate::opcode::CompoundBaseOp::Pow)
                        && (incoming.contains_key(&i)
                            || super::vm_loop_kernel_types::pow_const_exponent(self.code, i)
                                .is_none())
                    {
                        return None;
                    }
                    if stack.pop()? != K::Int || stack.pop()? != K::Int {
                        return None;
                    }
                    stack.push(K::Int);
                }
                // `%` on two Ints is the floored `mod`; on anything else the
                // generic path decides.
                OpCode::IntDiv
                | OpCode::IntMod
                | OpCode::Mod
                | OpCode::BitAnd
                | OpCode::BitOr
                | OpCode::BitXor
                | OpCode::BitShiftRight => {
                    if stack.pop()? != K::Int || stack.pop()? != K::Int {
                        return None;
                    }
                    stack.push(K::Int);
                }
                OpCode::NumLt
                | OpCode::NumLe
                | OpCode::NumGt
                | OpCode::NumGe
                | OpCode::NumEq
                | OpCode::NumNe => {
                    let y = stack.pop()?;
                    let x = stack.pop()?;
                    // Mixed Int/Num comparisons are left to the generic path;
                    // a `Rat` compares exactly with an `Int` or a `Rat`.
                    let rat = (x == K::Rat || y == K::Rat) && x.rational() && y.rational();
                    if !rat && (x != y || !x.numeric()) {
                        return None;
                    }
                    stack.push(K::Bool);
                }
                OpCode::Dup => stack.push(*stack.last()?),
                OpCode::Pop => {
                    stack.pop()?;
                }
                // Identities on an Int or Num: a pair's containerization and
                // the wrap that lets a callee bind a variable `is rw` (a sub
                // kernel's parameters are readonly).
                OpCode::ContainerizePair | OpCode::WrapVarRef { .. } => {
                    stack.last()?.slot_kind()?;
                }
                OpCode::CallFunc {
                    arity,
                    literal_native_args: 0,
                    ..
                }
                | OpCode::CallOnCodeVar {
                    arity,
                    local_slot: Some(_),
                    upvalue: None,
                    ..
                } => {
                    if *arity as usize > super::vm_kernel_compile::MAX_KERNEL_PARAMS
                        || self.t.calls.len() >= super::vm_loop_kernel_compile::MAX_CALLS
                    {
                        return None;
                    }
                    for _ in 0..*arity {
                        if stack.pop()? != K::Int {
                            return None;
                        }
                    }
                    self.t.calls.push((i as u32, *arity as u8));
                    stack.push(K::Int);
                }
                OpCode::LoadTrue => stack.push(K::Bool),
                OpCode::Not => {
                    (stack.pop()? == K::Bool).then_some(())?;
                    stack.push(K::Bool);
                }
                // Out of the iteration (ADR-18034 D2), from a body only
                // (`leaves` is 1 in a condition) and to a later op.
                OpCode::Next(None) | OpCode::Last(None) => {
                    if leaves != 0
                        || !stack.is_empty()
                        || !self.givens.is_empty()
                        || pending.is_some()
                        || !self.unassigned.iteration_may_end(start, end)
                    {
                        return None;
                    }
                    if matches!(op, OpCode::Next(None)) {
                        let to = next_target(self.code, start, end);
                        if to <= i {
                            return None;
                        }
                        edge(&mut incoming, to, &stack)?;
                        self.edge_state(start, to);
                    }
                    open = false;
                }
                OpCode::SetVarTypeHoisted { tc_idx, .. } => {
                    kernel_type(self.code, *tc_idx)?;
                }
                OpCode::SetVarTypeScoped { tc_idx, .. } => {
                    kernel_type(self.code, *tc_idx)?;
                    pending?;
                }
                // Settled here: the kinds agree or the region declines
                // (ADR-18034 D1).
                OpCode::TypeCheck(tc, ..) => {
                    let (want, unbox) = kernel_type(self.code, *tc)?;
                    pending?;
                    self.t.note_type(*tc);
                    let top = stack.pop()?;
                    if top == K::Bool && unbox {
                        stack.push(K::Int);
                    } else if top.slot_kind()? == want {
                        stack.push(top);
                    } else {
                        return None;
                    }
                }
                OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) => {
                    stack.pop()?.condition().then_some(())?;
                    edge(&mut incoming, *t as usize, &stack)?;
                    self.edge_state(start, *t as usize);
                }
                OpCode::Jump(t) => {
                    edge(&mut incoming, *t as usize, &stack)?;
                    self.edge_state(start, *t as usize);
                    open = false;
                }
                // `$s ~= "lit"` on an append-only `Str` slot (`vm_kernel_str`).
                OpCode::ConcatAssignLocal(s, _) => {
                    let rhs = stack.pop()?;
                    super::vm_kernel_str::append_typed(self.code, &self.t.slot_kind, *s, rhs)?;
                }
                OpCode::CheckReadOnly(n) => self.t.readonly_checks.push((false, *n)),
                OpCode::CheckReadOnlyModify(n) => self.t.readonly_checks.push((true, *n)),
                OpCode::MarkArrayShareSource(_) => {
                    stack.last()?.slot_kind()?;
                }
                // `$t := @a` / `$t := $u` (ADR-9291 D7): runs once per run,
                // no stack effect.
                OpCode::MarkConstantContext
                | OpCode::SetTermMark { .. }
                | OpCode::BindLocalAggregate { .. }
                | OpCode::BindLocalScalar { .. } => {}
                // `$t := <constant>`: the bind takes the constant itself.
                OpCode::BindLocalValue { .. }
                    if super::vm_loop_kernel_bind::bind_site(self.code, i).is_some() =>
                {
                    stack.pop()?;
                }
                OpCode::SetLocal(s)
                    if stack.last() == Some(&K::Bool)
                        && self.code.declared_constraint(*s as usize)
                            == crate::binding_desc::DeclaredConstraint::NativeInt =>
                {
                    stack.pop();
                    if self.t.slot_kind.get(s) != Some(&SlotKind::Int)
                        || (self.declared.contains(s) && !self.live.contains(s))
                    {
                        return None;
                    }
                }
                OpCode::SetLocal(s) => {
                    let v = stack.pop()?.slot_kind()?;
                    if self.loop_vars.contains(s) || self.t.slot_kind.get(s) != Some(&v) {
                        return None;
                    }
                    if self.declared.contains(s) && !self.live.contains(s) {
                        return None;
                    }
                    self.unassigned.assign(*s);
                }
                OpCode::SetVarDynamic { .. } => {
                    let slot = plain_decl(op)?;
                    if pending.is_some() || self.loop_vars.contains(&slot) {
                        return None;
                    }
                    // A declaration is fresh each iteration: it is not live
                    // until its store below.
                    self.live.retain(|s| *s != slot);
                    if !self.declared.contains(&slot) {
                        if self.t.slot_kind.contains_key(&slot) {
                            // A carried slot cannot also be declared here.
                            return None;
                        }
                        self.declared.push(slot);
                        if self.depth == 0 {
                            self.t.decls.push((i as u32, slot));
                        }
                    }
                    pending = Some(slot);
                }
                // A flattened `given` ladder (ADR-22515 D3) over an Int topic:
                // the entry stores the topic in the ladder's own slot, each
                // clause compares it with an Int literal, and the leave keeps
                // the one value the taken clause left.
                OpCode::GivenEnter {
                    slot,
                    tagged_source: false,
                    catch: None,
                    ..
                } => {
                    if pending.is_some() || self.loop_vars.contains(slot) || stack.pop()? != K::Int
                    {
                        return None;
                    }
                    if !self.declared.contains(slot) {
                        if self.t.slot_kind.contains_key(slot) {
                            return None;
                        }
                        self.declared.push(*slot);
                    }
                    if self
                        .t
                        .slot_kind
                        .insert(*slot, SlotKind::Int)
                        .is_some_and(|old| old != SlotKind::Int)
                    {
                        return None;
                    }
                    self.live.push(*slot);
                    self.givens.push(stack.len());
                }
                OpCode::WhenTest {
                    slot,
                    matcher_kind: crate::opcode::WhenMatcherKind::Literal,
                    keep_falsy: false,
                } => {
                    if stack.pop()? != K::Int || self.readable(*slot)? != SlotKind::Int {
                        return None;
                    }
                    stack.push(K::Bool);
                }
                OpCode::GivenLeave => {
                    let height = self.givens.pop()?;
                    if stack.len() != height + 1 {
                        return None;
                    }
                }
                OpCode::SetLocalDecl { slot, .. } => {
                    if pending != Some(*slot) {
                        return None;
                    }
                    pending = None;
                    if self.virt_store(*slot, &mut stack)? {
                        i += 1;
                        continue;
                    }
                    let v = stack.pop()?.slot_kind()?;
                    if self
                        .t
                        .slot_kind
                        .insert(*slot, v)
                        .is_some_and(|old| old != v)
                    {
                        return None;
                    }
                    self.live.push(*slot);
                }
                OpCode::NqpOp { id, arity: 2 }
                    if super::vm_loop_kernel_uniprop::uniprop_op(*id).is_some() =>
                {
                    if stack.pop()? != K::Int || stack.pop()? != K::Int {
                        return None;
                    }
                    stack.push(K::Int);
                }
                _ => return None,
            }
            i += 1;
        }
        // Every path of the body left it by `last` or by a bail.
        let left = !open && leaves == 0;
        if left {
            stack.clear();
        } else if !open {
            return None;
        }
        if stack.len() != leaves
            || !self.givens.is_empty()
            || pending.is_some()
            || stack.iter().any(super::vm_loop_kernel_types::k_is_pending)
            || !(self.unassigned.iteration_may_end(start, end) || left)
        {
            return None;
        }
        // The value a `while` condition leaves is branched on.
        if leaves == 1 && !stack[0].condition() {
            return None;
        }
        // The stack every edge brings to the segment's end.
        self.t.joins.insert((start, end), stack);
        Some(())
    }
}

/// Type the region with the carried slots' kinds. `None` declines. An op that
/// does not type bails when a jump goes around it (ADR-18034 D4), and so does
/// each call in `barred`.
// Cost: O(n * b), n = ops in the region, b = bail points.
pub(super) fn type_region(
    code: &CompiledCode,
    shape: &LoopShape,
    carried: &[(u32, SlotKind)],
    elem_reads: &[ElemRead],
    elem_stores: &[(u32, bool)],
    objs: &ObjPrograms,
    barred: &[u32],
) -> Option<Typed> {
    let ((.., aliases), mut bails) = super::vm_loop_kernel_types::carried_slots(code, shape)?;
    for &ip in barred {
        if !bails.covers(ip as usize) {
            bails.add(branch_of(code, shape, &bails, ip as usize)?)?;
        }
    }
    let elems = (elem_reads, elem_stores);
    loop {
        let known = (aliases.clone(), bails.clone());
        match type_with(code, shape, carried, elems, objs, known) {
            Ok(typed) => return Some(typed),
            Err(at) => bails.add(branch_of(code, shape, &bails, at?)?)?,
        }
    }
}

/// [`type_region`] with its bail points settled. `Err` names the op that does
/// not type, when it is one op.
// Cost: O(n), n = ops in the region.
fn type_with(
    code: &CompiledCode,
    shape: &LoopShape,
    carried: &[(u32, SlotKind)],
    (elem_reads, elem_stores): (&[ElemRead], &[(u32, bool)]),
    objs: &ObjPrograms,
    (aliases, bails): (Vec<(u32, u32)>, BailPoints),
) -> Result<Typed, Option<usize>> {
    let mut w = Walk {
        code,
        topic: shape.loop_var() == Some(LoopVar::Topic),
        str_var: match (*shape, shape.loop_var()) {
            (
                LoopShape::Range {
                    list: super::vm_loop_kernel_types::ListKind::Str,
                    ..
                },
                Some(LoopVar::Slot(s)),
            ) => Some(s),
            _ => None,
        },
        t: Typed {
            slot_kind: carried.iter().copied().collect(),
            aliases,
            bails,
            decls: Vec::new(),
            readonly_checks: Vec::new(),
            num_sites: Vec::new(),
            elems_sites: Vec::new(),
            calls: Vec::new(),
            joins: BTreeMap::new(),
            str_keys: false,
            upvalue_index_reads: false,
            named_stores: Vec::new(),
            lex_free_sites: Vec::new(),
            free_reads: Vec::new(),
            objs: objs.clone(),
            virt_lanes: BTreeMap::new(),
            virt_decls: Vec::new(),
            strv: super::vm_loop_kernel_strv::StrvTyped::new(carried),
            temp_lanes: BTreeMap::new(),
            nqp_written: Vec::new(),
            nqp_virt_bound: Vec::new(),
            type_consts: Vec::new(),
            param_types: Vec::new(),
            hash: Default::default(),
        },
        loop_vars: Vec::new(),
        declared: Vec::new(),
        live: Vec::new(),
        depth: 0,
        elem_reads,
        elem_stores,
        objs,
        givens: Vec::new(),
        unassigned: Unassigned::default(),
        edges: BTreeMap::new(),
        at: None,
    };
    for tc in carried.iter().filter_map(|c| typed_carried(code, c.0)) {
        w.t.note_type(tc);
    }
    if let Some(LoopVar::Slot(s)) = shape.loop_var() {
        // A `Str` list's variable holds no machine value (`K::StrItem`).
        if w.str_var.is_none() {
            w.t.slot_kind.insert(s, SlotKind::Int);
        }
        w.loop_vars.push(s);
    }
    if let LoopShape::Range { body, .. } = *shape
        && let Some(OpCode::ForLoop(spec)) = body.0.checked_sub(1).and_then(|ip| code.ops.get(ip))
    {
        w.t.note_param(spec);
    }
    for (start, end, leaves) in shape.segments() {
        if w.segment(start, end, leaves).is_none() {
            return Err(w.at);
        }
    }
    Ok(w.t)
}
