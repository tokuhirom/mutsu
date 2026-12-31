//! String comparisons in a compiled body: the six operators on two plain
//! `Str`s or numbers, and their fused forms, whose operands are read in place.
//!
//! `$c eq 'a'` and `$a lt $b` compile to one body op each
//! (`StrEqLocalConst`, `StrCmpLocals`). `SOp::StrCmpRead` keeps them one op:
//! it borrows both strings where they are, so nothing is pushed that a frame
//! continuing at the op would have to know about.

use super::vm_method_frame_plan::{LocalInit, MethodFramePlan};
use super::vm_operator_values::StrCmp;
use super::vm_spec_body::SOp;
use super::vm_spec_body_shape::local_index;
use super::vm_spec_exec::SpecRun;
use super::*;

/// Where a `StrCmpRead` finds an operand.
#[derive(Debug, Clone, Copy)]
pub(super) enum StrFrom {
    /// The body's own scalar.
    Local(u8),
    /// A positional argument.
    Param(u8),
    /// The body's constant.
    Const(u16),
}

/// `op` as a `StrCmpRead`, when it is a fused string comparison whose
/// variables are the body's own scalars (`declared`) or plain positional
/// parameters (`inv_offset`: the invocant's place in `def`'s parameters).
// Cost: O(d), d = declared locals.
pub(super) fn str_cmp_op(
    body: &CompiledCode,
    op: &OpCode,
    (declared, plan): (&[u32], &MethodFramePlan),
    (def, inv_offset): (&crate::runtime::MethodDef, usize),
) -> Option<SOp> {
    let read = |slot: u32| {
        if let Some(k) = local_index(declared, slot) {
            return Some(StrFrom::Local(k));
        }
        let LocalInit::Param(p) = plan.locals.get(slot as usize)? else {
            return None;
        };
        let p = *p as usize;
        // An `is copy` parameter the body stores into has a slot of its own
        // from the store on.
        let pd = def.param_defs.get(p);
        if pd.is_some_and(|pd| pd.named || pd.traits.iter().any(|t| t == "copy")) {
            return None;
        }
        Some(StrFrom::Param(
            u8::try_from(p.checked_sub(inv_offset)?).ok()?,
        ))
    };
    match *op {
        OpCode::StrEqLocalConst {
            slot,
            const_idx,
            negate,
        } => {
            body.constants.get(const_idx as usize)?.as_str()?;
            Some(SOp::StrCmpRead {
                cmp: if negate { StrCmp::Ne } else { StrCmp::Eq },
                left: read(slot)?,
                right: StrFrom::Const(u16::try_from(const_idx).ok()?),
            })
        }
        OpCode::StrCmpLocals { left, right, kind } => Some(SOp::StrCmpRead {
            cmp: StrCmp::from_u8(kind)?,
            left: read(left)?,
            right: read(right)?,
        }),
        _ => None,
    }
}

/// `a cmp b` on two plain `Str`s, `Int`s or `Num`s; `None` for any other
/// operand (an object's own `Str`, an undefined value that warns).
// Cost: O(p), p = common prefix; O(1) for `eq`/`ne` when the lengths differ;
// for a number, plus its digits.
pub(super) fn str_cmp(cmp: StrCmp, a: &Value, b: &Value) -> Option<bool> {
    let holds = |a: &str, b: &str| match cmp {
        StrCmp::Eq => crate::builtins::str_prim::str_eq(a, b),
        StrCmp::Ne => !crate::builtins::str_prim::str_eq(a, b),
        _ => cmp.holds(crate::builtins::str_prim::str_order(a, b)),
    };
    if let (Some(a), Some(b)) = (a.as_str(), b.as_str()) {
        return Some(holds(a, b));
    }
    if let (Some(a), Some(b), StrCmp::Eq | StrCmp::Ne) = (a.as_int(), b.as_int(), cmp) {
        return Some((a == b) == (cmp == StrCmp::Eq));
    }
    let plain =
        |v: &Value| v.is_str_value() || matches!(v.view(), ValueView::Int(_) | ValueView::Num(_));
    (plain(a) && plain(b)).then(|| holds(&a.str_context_cow(), &b.str_context_cow()))
}

/// `StrCmpRead`: the comparison on its operands where they lie.
// Cost: as `str_cmp`, plus O(i) for argument `i`.
pub(super) fn str_cmp_read(
    run: &SpecRun<'_>,
    locals: &[Value],
    (cmp, left, right): (StrCmp, StrFrom, StrFrom),
) -> Option<bool> {
    let find = |from: StrFrom| match from {
        StrFrom::Local(k) => locals.get(usize::from(k)),
        StrFrom::Const(c) => run.body.constants.get(usize::from(c)),
        StrFrom::Param(i) => {
            // A named argument written before it shifts it, as `SOp::Param`.
            let args = run.args.get(..=usize::from(i))?;
            if !run.target.closure && args.iter().any(Value::is_string_pair_value) {
                return None;
            }
            args.last()
        }
    };
    str_cmp(cmp, find(left)?, find(right)?)
}
