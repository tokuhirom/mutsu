//! Loop kernels: the `Str` value lanes of a run (ADR-22513 D1, D2, D4).
//!
//! A `Str` value slot (`SlotKind::Str`) and each `~` of the region own one
//! lane: a `Value` held here, in the run's `LoopCtx`, never in a machine word.
//! The kernel only names lanes by index; every lane read or write is a call
//! of one of the leaf helpers below (D5).
//!
//! A slot's lane also keeps the value the slot held when the current
//! iteration began, once the iteration replaced it (`start`, stamped with
//! the iteration). The header of every iteration bumps the iteration
//! (`iter`), so the lane's value is the new start; a bail hands the start
//! value back to the slot, so the generic rerun begins from the value the
//! bailed iteration began with (D4). A `Str` made and dropped inside an
//! iteration has no identity and no `DESTROY`, so building it again on the
//! rerun is not observable.

use super::vm_loop_kernel_compile::LoopCtx;
use super::*;

/// The most lanes (`Str` value slots and `~` results) one region uses.
pub(super) const MAX_STRV: usize = 8;

/// The lanes of one run.
pub(crate) struct StrLanes {
    /// Each lane's value; a slot's lane holds the slot's current value.
    pub(super) cur: [Value; MAX_STRV],
    /// For the slot lanes `0..slots`: the value at the start of the
    /// iteration `stamp` names, when that iteration replaced it.
    pub(super) start: [Value; MAX_STRV],
    /// The iteration (`iter`) whose start value `start` holds; any other
    /// means the lane has not been replaced in the current iteration, so
    /// `cur` is the start value.
    pub(super) stamp: [u64; MAX_STRV],
    /// The current iteration: the kernel's header bumps it (D4).
    pub(super) iter: u64,
    /// The lanes that belong to carried slots (the first ones).
    pub(super) slots: usize,
}

impl StrLanes {
    /// No lane in use: every run's context starts with this.
    pub(super) const EMPTY: StrLanes = StrLanes {
        cur: [const { Value::NIL }; MAX_STRV],
        start: [const { Value::NIL }; MAX_STRV],
        stamp: [0; MAX_STRV],
        iter: 1,
        slots: 0,
    };

    /// Give the next slot lane the slot's value `v`, a plain `Str`.
    // Cost: O(1).
    pub(super) fn push_slot(&mut self, v: Value) -> Option<()> {
        let lane = self.slots;
        if lane >= MAX_STRV {
            return None;
        }
        self.cur[lane] = v;
        self.slots += 1;
        Some(())
    }

    /// Lane `lane` takes `v`. A slot lane keeps the value it replaces when
    /// that is the iteration's start value (D4), releasing the start value
    /// of an earlier iteration; any other replaced value is released.
    // Cost: O(1), plus the release of one value.
    pub(super) fn set(&mut self, lane: usize, v: Value) {
        let old = std::mem::replace(&mut self.cur[lane], v);
        if lane < self.slots && self.stamp[lane] != self.iter {
            self.stamp[lane] = self.iter;
            self.start[lane] = old;
        }
    }

    /// The value lane `lane` held when the current iteration began.
    // Cost: O(1).
    fn take_start(&mut self, lane: usize) -> Value {
        let cur = std::mem::replace(&mut self.cur[lane], Value::NIL);
        if self.stamp[lane] == self.iter {
            std::mem::replace(&mut self.start[lane], Value::NIL)
        } else {
            cur
        }
    }
}

/// How a `~` operand reaches the helper (`kernel_strv_concat`'s `desc`).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum StrOperand {
    /// The lane at this index.
    Lane = 0,
    /// The `Str` constant at this index.
    Const = 1,
    /// A machine `Int`.
    Int = 2,
    /// The `Str` constant `w & 0xffff` of the inlined call at index
    /// `w >> 16` (ADR-22513 D3).
    Inline = 3,
    /// The attribute `w` names (`attr_word`) of a carried object, read in
    /// place (ADR-22513 D3).
    Attr = 4,
}

/// `kernel_strv_concat`'s descriptor: the destination lane and the two
/// operands' kinds.
// Cost: O(1).
pub(super) fn concat_desc(dst: u8, a: StrOperand, b: StrOperand) -> i64 {
    i64::from(dst) | (a as i64) << 8 | (b as i64) << 11
}

/// An `Attr` operand's word: the layout in the high 32 bits, then the
/// object's local slot and the layout slot, 16 bits each. `None` when
/// either does not fit.
// Cost: O(1).
pub(super) fn attr_word(slot: u32, layout: u32, attr: u32) -> Option<i64> {
    let (slot, attr) = (u16::try_from(slot).ok()?, u16::try_from(attr).ok()?);
    Some((u64::from(layout) << 32 | u64::from(slot) << 16 | u64::from(attr)) as i64)
}

/// `kernel_strv_set`'s descriptor: store lane `src` into slot lane `dst`,
/// moving it out of `src` when `take` (a `~` result, read once).
// Cost: O(1).
pub(super) fn set_desc(dst: u8, src: u8, take: bool) -> i64 {
    i64::from(dst) | i64::from(src) << 8 | i64::from(take) << 16
}

/// A `~` operand, borrowed where it lives (a lane, a constant, an
/// attribute) or a machine `Int`: the join reads it without a reference
/// count.
#[derive(Clone, Copy)]
pub(super) enum Operand<'a> {
    Int(i64),
    Val(&'a Value),
}

impl crate::builtins::str_prim::PlainPiece for Operand<'_> {
    // Cost: O(1).
    fn piece(&self) -> Option<crate::builtins::str_prim::Piece<'_>> {
        use crate::builtins::str_prim::Piece;
        Some(match self {
            Operand::Int(i) => Piece::Int(*i),
            Operand::Val(v) => Piece::Val(v),
        })
    }

    // Cost: O(1). A borrowed operand is never the only holder of its text.
    fn take_unique_flat(&mut self) -> Option<std::sync::Arc<crate::value::StrBody>> {
        None
    }
}

/// The operand `w` of kind `tag`, other than an attribute.
// Cost: O(1).
pub(super) fn operand<'a>(
    lanes: &'a StrLanes,
    code: &'a CompiledCode,
    objs: &'a crate::opcode::kernel_slot::ObjPrograms,
    tag: i64,
    w: i64,
) -> Operand<'a> {
    match tag {
        0 => Operand::Val(&lanes.cur[w as usize]),
        1 => Operand::Val(&code.constants[w as usize]),
        2 => Operand::Int(w),
        _ => Operand::Val(&objs.inlines[(w >> 16) as usize].strs[(w & 0xffff) as usize]),
    }
}

/// The two pieces joined (`str_prim`'s joiner).
// Cost: O(m), m = the result's bytes.
fn join(a: Operand<'_>, b: Operand<'_>) -> Value {
    // Every piece is a plain `Str` or an `Int`, so the joiner answers.
    crate::builtins::str_prim::Joiner::join_plain_pieces(&mut [a, b]).unwrap_or(Value::NIL)
}

/// `a ~ b` into lane `desc & 0xff`, joined as the plain-operand branch of
/// `infix:<~>` joins plain `Str` and `Int` pieces (`str_prim`'s joiner, which a
/// method kernel's `~` uses too): the typing pass admits only `Str` lanes,
/// `Str` constants, machine `Int`s and at most one attribute of a carried
/// object, and the entry checked that no user `infix:<~>` or `^find_method`
/// could answer instead. Answers 0, or 1 (a decline: the iteration bails)
/// when an attribute operand is no longer a plain `Str` or a generation or
/// the spec gate epoch moved since the entry (as `loop_obj_read`).
///
/// # Safety
/// `interp` is the live interpreter and `ctx` the live `LoopCtx` of the run
/// that calls it, whose `code` is the code the kernel was compiled for, and
/// its `objs` the programs the kernel was compiled with; `desc` comes from
/// [`concat_desc`] with lanes, constants and attributes the typing pass
/// checked.
// Cost: O(m), m = the result's bytes; plus one attribute read under the
// instance's read guard.
pub(super) unsafe extern "C" fn kernel_strv_concat(
    interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    desc: u32,
    a: i64,
    b: i64,
) -> i64 {
    // SAFETY: see the function's safety contract. The interpreter is only
    // read here, and nothing else uses it during the native run.
    let (interp, code, objs) = unsafe { (&*interp, &*(*ctx).code, &*(*ctx).objs) };
    // SAFETY: as above; the run's context is not otherwise borrowed.
    let ctx = unsafe { &mut *ctx };
    let desc = i64::from(desc);
    let (ta, tb) = ((desc >> 8) & 7, (desc >> 11) & 7);
    let attr = StrOperand::Attr as i64;
    let joined = if ta != attr && tb != attr {
        join(
            operand(&ctx.strv, code, objs, ta, a),
            operand(&ctx.strv, code, objs, tb, b),
        )
    } else {
        use super::vm_loop_kernel_obj::{obj_attr_with, obj_guard_holds};
        if !obj_guard_holds(interp, ctx.obj_guard) {
            return 1;
        }
        let (w, other) = if ta == attr {
            (a, operand(&ctx.strv, code, objs, tb, b))
        } else {
            (b, operand(&ctx.strv, code, objs, ta, a))
        };
        let (layout, slot, index) = ((w as u64 >> 32) as u32, (w >> 16) & 0xffff, w & 0xffff);
        let Some(target) = interp.locals.get(slot as usize) else {
            return 1;
        };
        let joined = obj_attr_with(target, layout, index as usize, |v| {
            let v = Operand::Val(v.is_str_value().then_some(v)?);
            Some(if ta == attr {
                join(v, other)
            } else {
                join(other, v)
            })
        });
        match joined {
            Some(j) => j,
            None => return 1,
        }
    };
    ctx.strv.set((desc & 0xff) as usize, joined);
    0
}

/// `$t = <lane>`: the value of lane `src` into slot lane `dst`.
///
/// # Safety
/// As [`kernel_strv_concat`], with `desc` from [`set_desc`].
// Cost: O(1).
pub(super) unsafe extern "C" fn kernel_strv_set(
    _interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    desc: u32,
    _a: i64,
    _b: i64,
) -> i64 {
    // SAFETY: see the function's safety contract.
    let lanes = unsafe { &mut (*ctx).strv };
    let (dst, src) = ((desc & 0xff) as usize, ((desc >> 8) & 0xff) as usize);
    let v = if desc >> 16 != 0 {
        std::mem::replace(&mut lanes.cur[src], Value::NIL)
    } else {
        lanes.cur[src].clone()
    };
    lanes.set(dst, v);
    0
}

/// The `Str` read helper of an inlined call (ADR-22513 D3): the attribute
/// `a` names (the layout in the high 32 bits, the layout slot in the low) of
/// the carried object in local `slot`, read as the method kernel's `$!x`
/// reads it, into lane `lane`. Declines when a generation or the spec gate
/// epoch moved since the entry (as `loop_obj_read`), or the value is not a
/// plain `Str`.
///
/// # Safety
/// `interp` is the live interpreter and `ctx` the loop context the kernel
/// entry passed in; `lane` is one the typing pass assigned.
// Cost: O(1), one slot read under the instance's read guard.
pub(super) unsafe extern "C" fn loop_obj_read_str(
    interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    slot: u32,
    a: i64,
    lane: i64,
    _out: *mut u64,
) -> u32 {
    use super::vm_loop_kernel_obj::{
        OBJ_READ_DECLINE, OBJ_READ_OK, obj_attr_value, obj_guard_holds,
    };
    // SAFETY: see the function's safety contract. The interpreter is only
    // read here, and nothing else uses it during the native run.
    let (interp, ctx) = unsafe { (&*interp, &mut *ctx) };
    if !obj_guard_holds(interp, ctx.obj_guard) {
        return OBJ_READ_DECLINE;
    }
    let Some(target) = interp.locals.get(slot as usize) else {
        return OBJ_READ_DECLINE;
    };
    let (layout, index) = ((a as u64 >> 32) as u32, a as u32);
    match obj_attr_value(target, layout, index as usize) {
        Some(super::vm_method_kernel_value::KV::S(v)) if v.is_str_value() => {
            ctx.strv.set(lane as usize, v);
            OBJ_READ_OK
        }
        _ => OBJ_READ_DECLINE,
    }
}

impl Interpreter {
    /// Whether local `slot`, holding `v`, can be a `Str` value slot of a
    /// kernel run: a plain `Str`, and when the region assigns it, a slot the
    /// lean scalar store serves (no container, Proxy or type constraint, not
    /// readonly), which nothing in an admitted region can change, so asking
    /// once stands for every store the kernel skips (ADR-22513 D1).
    // Cost: O(1) latches, plus one env probe for an assigned slot.
    pub(super) fn strv_slot_ok(
        &self,
        code: &CompiledCode,
        slot: u32,
        v: &Value,
        assigned: bool,
    ) -> bool {
        v.is_str_value()
            && (!assigned
                || (code.local_attr_key(slot as usize).is_none()
                    && self.concat_in_place_gates(code, slot as usize).is_some()))
    }

    /// Whether `~` in a kernel answers as the plain-operand branch of
    /// `infix:<~>` does: no user `infix:<~>` and no user `^find_method`.
    // Cost: O(1).
    pub(super) fn strv_concat_ok(&self) -> bool {
        !crate::runtime::find_method_intercept::any_user_find_method()
            && !self.plain_infix_override("infix:<~>")
    }

    /// The end of a run for `Str` value slot `slot`, whose lane is `lane`:
    /// its final value (a bail's: the bailed iteration's start value) goes
    /// into the slot through the ordinary store when it changed.
    // Cost: O(1) plus the store.
    pub(super) fn strv_writeback(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        lanes: &mut StrLanes,
        lane: usize,
        bailed: bool,
    ) -> Result<(), RuntimeError> {
        let v = if bailed {
            lanes.take_start(lane)
        } else {
            std::mem::replace(&mut lanes.cur[lane], Value::NIL)
        };
        if self
            .locals
            .get(slot as usize)
            .is_some_and(|old| old.same_binding(&v))
        {
            return Ok(());
        }
        self.stack.push(v);
        self.exec_set_local_op(code, slot)?;
        self.publish_state_local(code, slot);
        Ok(())
    }
}
