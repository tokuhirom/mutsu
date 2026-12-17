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
    fn set(&mut self, lane: usize, v: Value) {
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
}

/// `kernel_strv_concat`'s descriptor: the destination lane and the two
/// operands' kinds.
// Cost: O(1).
pub(super) fn concat_desc(dst: u8, a: StrOperand, b: StrOperand) -> i64 {
    i64::from(dst) | (a as i64) << 8 | (b as i64) << 10
}

/// `kernel_strv_set`'s descriptor: store lane `src` into slot lane `dst`,
/// moving it out of `src` when `take` (a `~` result, read once).
// Cost: O(1).
pub(super) fn set_desc(dst: u8, src: u8, take: bool) -> i64 {
    i64::from(dst) | i64::from(src) << 8 | i64::from(take) << 16
}

/// A `~` operand, borrowed where it lives (a lane, a constant) or a
/// machine `Int`: the join reads it without a reference count.
enum Operand<'a> {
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

/// The operand `w` of kind `tag`.
// Cost: O(1).
fn operand<'a>(lanes: &'a StrLanes, code: &'a CompiledCode, tag: i64, w: i64) -> Operand<'a> {
    match tag {
        0 => Operand::Val(&lanes.cur[w as usize]),
        1 => Operand::Val(&code.constants[w as usize]),
        _ => Operand::Int(w),
    }
}

/// `a ~ b` into lane `desc & 0xff`, joined as the plain-operand branch of
/// `infix:<~>` joins plain `Str` and `Int` pieces (`str_prim`'s joiner, which a
/// method kernel's `~` uses too): the typing pass admits only `Str` lanes,
/// `Str` constants and machine `Int`s, and the entry checked that no user
/// `infix:<~>` or `^find_method` could answer instead. Never declines.
///
/// # Safety
/// `ctx` is the live `LoopCtx` of the run that calls it, whose `code` is the
/// code the kernel was compiled for; `desc` comes from [`concat_desc`] with
/// lanes and constants the typing pass checked.
// Cost: O(m), m = the result's bytes.
pub(super) unsafe extern "C" fn kernel_strv_concat(
    _interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    desc: u32,
    a: i64,
    b: i64,
) -> i64 {
    // SAFETY: see the function's safety contract.
    let (ctx, code) = unsafe { (&mut *ctx, &*(*ctx).code) };
    let desc = i64::from(desc);
    let mut pieces = [
        operand(&ctx.strv, code, (desc >> 8) & 3, a),
        operand(&ctx.strv, code, (desc >> 10) & 3, b),
    ];
    // Every piece is a plain `Str` or an `Int`, so the joiner answers.
    let joined =
        crate::builtins::str_prim::Joiner::join_plain_pieces(&mut pieces).unwrap_or(Value::NIL);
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
            && !self.user_infix_override("infix:<~>")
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
