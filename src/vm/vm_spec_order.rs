//! `cmp`, `<=>` and `leg` of plain values in a compiled body, and the numeric
//! comparisons that read their answer (`($a cmp $b) == Less`).
//!
//! A user `infix` keeps every compiled body out (`USER_INFIX_DECLS`), except
//! one that takes only values of user types, which no operand here but an enum
//! key can be.

use super::vm_method_kernel_value::NumCmp;
use super::*;
use crate::value::EnumValue;
use std::cmp::Ordering;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum OrderOp {
    /// `cmp`
    Cmp,
    /// `<=>`
    Numeric,
    /// `leg`
    Str,
}

/// The largest integer below which every `Int` is a `Num` exactly.
const EXACT_IN_NUM: u64 = 1 << 53;

/// `a op b` of two plain `Int`s or `Num`s (`cmp`, `<=>`) or two plain `Str`s
/// (`cmp`, `leg`). `None` for any other operands, a NaN, and an `Int` a `Num`
/// cannot hold.
// Cost: O(1) for numbers; O(p) for strings, p = common prefix.
pub(super) fn order(op: OrderOp, a: &Value, b: &Value) -> Option<Value> {
    let numeric = op != OrderOp::Str;
    let by = match (a.view(), b.view()) {
        (ValueView::Int(x), ValueView::Int(y)) if numeric => x.cmp(&y),
        (ValueView::Num(x), ValueView::Num(y)) if numeric => ordered(x, y)?,
        (ValueView::Int(x), ValueView::Num(y)) if numeric => ordered(exact(x)?, y)?,
        (ValueView::Num(x), ValueView::Int(y)) if numeric => ordered(x, exact(y)?)?,
        (ValueView::Str(_), ValueView::Str(_)) if op != OrderOp::Numeric => {
            crate::builtins::str_prim::str_order(a.as_str()?, b.as_str()?)
        }
        _ => return None,
    };
    Some(crate::runtime::make_order(by))
}

/// `x` as a `Num`, when that is exact.
// Cost: O(1).
fn exact(x: i64) -> Option<f64> {
    (x.unsigned_abs() <= EXACT_IN_NUM).then_some(x as f64)
}

/// The order of two finite `Num`s that are not both zero (`-0e0 cmp 0e0`).
// Cost: O(1).
fn ordered(x: f64, y: f64) -> Option<Ordering> {
    if !x.is_finite() || !y.is_finite() || (x == 0.0 && y == 0.0) {
        return None;
    }
    x.partial_cmp(&y)
}

/// Whether `a` or `b` is an enum key.
// Cost: O(1).
pub(super) fn has_enum(a: &Value, b: &Value) -> bool {
    matches!(a.view(), ValueView::Enum { .. }) || matches!(b.view(), ValueView::Enum { .. })
}

/// `a cmp b` where an enum key stands for its `Int` and the other operand is
/// one too or a plain `Int`.
// Cost: O(1).
pub(super) fn enum_num_cmp(cmp: NumCmp, a: &Value, b: &Value) -> Option<bool> {
    let int = |v: &Value| match v.view() {
        ValueView::Int(i) => Some(i),
        ValueView::Enum {
            value: EnumValue::Int(i),
            ..
        } => Some(*i),
        _ => None,
    };
    let (x, y) = (int(a)?, int(b)?);
    Some(match cmp {
        NumCmp::Eq => x == y,
        NumCmp::Ne => x != y,
        NumCmp::Lt => x < y,
        NumCmp::Le => x <= y,
        NumCmp::Gt => x > y,
        NumCmp::Ge => x >= y,
    })
}
