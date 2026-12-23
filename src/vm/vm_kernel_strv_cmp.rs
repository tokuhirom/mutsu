//! Loop kernels: `eq` / `ne` / `.chars` over `Str` value lanes (ADR-22513
//! D2). The kernel names lanes and constants by index; the comparison and
//! the count are the leaf helpers below, through the one `str_prim`
//! implementation the generic ops use.

use super::vm_kernel_strv::{Operand, StrOperand, operand};
use super::vm_loop_kernel_compile::LoopCtx;
use super::vm_operator_values::StrCmp;
use super::*;

/// `kernel_strv_eq`'s descriptor: the two operands' kinds, and whether the
/// answer is negated (`ne`).
// Cost: O(1).
pub(super) fn eq_desc(a: StrOperand, b: StrOperand, kind: u8) -> i64 {
    (a as i64) << 8 | (b as i64) << 11 | i64::from(kind & 7) << 16
}

/// `a eq b` (or `ne` / `lt` / `gt` / `le` / `ge`, the descriptor's
/// `StrCmp` kind) of two plain `Str`s, a lane's or a constant's, as the
/// built-in operators compare two plain `Str`s (`str_prim::str_eq`,
/// `str_prim::str_order`): 1 when it holds, 0 otherwise. The typing pass
/// admits only lanes and `Str` constants, and the entry checked that no user
/// candidate of any of the six operators or `^find_method` could answer
/// instead.
///
/// # Safety
/// `ctx` is the live `LoopCtx` of the run that calls it, whose `code` is the
/// code the kernel was compiled for; `desc` comes from [`eq_desc`] with lanes
/// and constants the typing pass checked.
// Cost: O(p), p = common prefix; O(1) when the lengths differ.
pub(super) unsafe extern "C" fn kernel_strv_eq(
    _interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    desc: u32,
    a: i64,
    b: i64,
) -> i64 {
    // SAFETY: see the function's safety contract; the run's context is only
    // read here.
    let (ctx, code, objs) = unsafe { (&*ctx, &*(*ctx).code, &*(*ctx).objs) };
    let desc = i64::from(desc);
    let text = |tag: i64, w: i64| match operand(&ctx.strv, code, objs, tag, w) {
        Operand::Val(v) => v.as_str(),
        Operand::Int(_) => None,
    };
    let (Some(x), Some(y)) = (text((desc >> 8) & 7, a), text((desc >> 11) & 7, b)) else {
        // Unreachable for what the typing pass admits.
        return 0;
    };
    let holds = match StrCmp::from_u8(((desc >> 16) & 7) as u8) {
        Some(StrCmp::Eq) => crate::builtins::str_prim::str_eq(x, y),
        Some(StrCmp::Ne) => !crate::builtins::str_prim::str_eq(x, y),
        Some(cmp) => cmp.holds(crate::builtins::str_prim::str_order(x, y)),
        // Unreachable for what the typing pass admits.
        None => false,
    };
    i64::from(holds)
}

/// `.chars` of lane `lane`'s plain `Str`, as the built-in method counts it
/// (`str_prim::chars`); the entry checked the call site reaches that method.
///
/// # Safety
/// `ctx` is the live `LoopCtx` of the run that calls it; `lane` is a lane the
/// typing pass assigned.
// Cost: O(1) amortized (the grapheme index is cached per payload); O(n) for
// a short uncached `Str`.
pub(super) unsafe extern "C" fn kernel_strv_chars(
    _interp: *mut Interpreter,
    ctx: *mut LoopCtx,
    _desc: u32,
    lane: i64,
    _b: i64,
) -> i64 {
    // SAFETY: see the function's safety contract; the run's context is only
    // read here.
    let ctx = unsafe { &*ctx };
    crate::builtins::str_prim::chars(&ctx.strv.cur[lane as usize]) as i64
}

/// The `.chars` call `op` names: `(name_idx, receiver variable)`, or `None`
/// for any other op. A 0-argument call with no modifier, as `.Num` sites
/// (`num_method_call`).
// Cost: O(1).
pub(super) fn chars_call(code: &CompiledCode, op: &OpCode) -> Option<(u32, Option<u32>)> {
    let (name_idx, target) = match op {
        OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_name_idx,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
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
    match code.constants.get(name_idx as usize).map(|v| v.view()) {
        Some(ValueView::Str(s)) if &**s == "chars" => Some((name_idx, target)),
        _ => None,
    }
}

impl Interpreter {
    /// Whether `eq` / `ne` / `lt` / `gt` / `le` / `ge` in a kernel answer as
    /// the built-in operators do on
    /// two plain `Str`s: no user candidate of either and no user
    /// `^find_method` (the operators coerce through `.Stringy`).
    // Cost: O(1).
    pub(super) fn strv_cmp_ok(&self) -> bool {
        !crate::runtime::find_method_intercept::any_user_find_method()
            && StrCmp::ALL
                .iter()
                .all(|cmp| !self.plain_infix_override(cmp.infix_name()))
    }

    /// Whether the `.chars` call at `ip` reaches the built-in method on a
    /// plain `Str`: the method-site lane (which refuses an augmented, wrapped
    /// or `find_method`-intercepted call) answers a sample with the count
    /// `kernel_strv_chars` would give. A lane holds only plain `Str`s, and a
    /// kernel runs no code that could change the method, so one answer
    /// stands for the run.
    // Cost: O(1), one lane probe.
    pub(super) fn strv_chars_site_ok(&mut self, code: &CompiledCode, ip: usize) -> bool {
        let Some((name_idx, target)) = code.ops.get(ip).and_then(|op| chars_call(code, op)) else {
            return false;
        };
        // A combining mark: the count is of graphemes, not codepoints.
        let sample = Value::str("ae\u{301}b".to_string());
        let expect = crate::builtins::str_prim::chars(&sample);
        self.stack.push(sample);
        let answer = self.site_lane_answer(code, ip, name_idx, 0, target);
        self.stack.pop();
        matches!(answer.map(|a| a.result), Some(Ok(v)) if matches!(v.view(), ValueView::Int(n) if usize::try_from(n) == Ok(expect)))
    }
}
