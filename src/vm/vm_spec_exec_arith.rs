//! `/`, `div`, `**` and exact-rational `+ - *` in a compiled body of the
//! specializing tier (ADR-23196 C1), on the plain values the interpreter's
//! own operators answer without a coercion, a junction or an overflow scope.
//! A user `infix` keeps every compiled body out (`USER_INFIX_DECLS`).

use super::vm_method_kernel_value::NumCmp;
use super::vm_spec_ops::DivOp;
use super::*;
use crate::builtins::arith::{RatOp, plain_rat_small};

/// The number behind an array or hash element's own container.
// Cost: O(1).
#[inline]
fn uncelled(v: &Value) -> std::borrow::Cow<'_, Value> {
    match v.as_container_ref() {
        Some(cell) => std::borrow::Cow::Owned(cell.load()),
        None => std::borrow::Cow::Borrowed(v),
    }
}

/// `a op b`, or `None` for operands the frame's op has to coerce, widen or
/// refuse (a zero divisor's Failure belongs to the frame).
// Cost: O(log min(|n|, |d|)) for a Rat result (its gcd); O(1) otherwise.
pub(super) fn divide(op: DivOp, a: &Value, b: &Value) -> Option<Value> {
    let (a, b) = (&*uncelled(a), &*uncelled(b));
    match op {
        DivOp::Div => plain_rat_small(a, b, RatOp::Div).or_else(|| {
            let (x, y) = float_pair(a, b)?;
            (y != 0.0).then(|| Value::num(x / y))
        }),
        DivOp::IntDiv => {
            let (x, y) = (a.as_int()?, b.as_int()?);
            let q = (y != 0).then(|| x.checked_div(y))??;
            // Floored, as `int_div`.
            let down = x % y != 0 && (x < 0) != (y < 0);
            Some(Value::int(q - i64::from(down)))
        }
        // (A zero divisor's error is the frame's.)
        DivOp::IntMod => {
            let (x, y) = (a.as_int()?, b.as_int()?);
            (y != 0).then(|| Value::int(crate::builtins::arith::int_mod_i64(x, y)))
        }
        DivOp::Mod => {
            if let (Some(x), Some(y)) = (a.as_int(), b.as_int()) {
                return (y != 0).then(|| Value::int(crate::builtins::arith::int_mod_i64(x, y)));
            }
            // (A Rat's denominator is no zero in either operand.)
            let real = |v: &Value| match v.as_rat_parts() {
                Some((n, d)) => (d > 0).then_some(n != 0),
                None => v
                    .as_int()
                    .map(|i| i != 0)
                    .or_else(|| v.as_num().map(|f| f != 0.0)),
            };
            real(a)?;
            real(b)?.then(|| crate::builtins::arith_mod(a.clone(), b.clone()).ok())?
        }
        // (Its zero divisor is a Failure, the frame's as well.)
        DivOp::Divisible(wanted) => {
            let zero = |v: &Value| match v.as_rat_parts() {
                Some((n, _)) => Some(n == 0),
                None => v
                    .as_int()
                    .map(|i| i == 0)
                    .or_else(|| v.as_num().map(|f| f == 0.0)),
            };
            Some(Value::truth(zero(&divide(DivOp::Mod, a, b)?)? == wanted))
        }
        DivOp::NativePow => Some(Value::int(crate::runtime::nqp_native::pow_i(
            a.as_int()?,
            b.as_int()?,
        ))),
        DivOp::Pow => {
            if let (Some(x), Some(y)) = (a.as_int(), b.as_int()) {
                return Some(Value::int(x.checked_pow(u32::try_from(y).ok()?)?));
            }
            a.as_num()?;
            (b.as_int().is_some() || b.as_num().is_some())
                .then(|| crate::builtins::arith_pow(a.clone(), b.clone()))
        }
    }
}

/// `-v`, or `None` for an operand the frame has to coerce or widen.
// Cost: O(1).
pub(super) fn negate(v: &Value) -> Option<Value> {
    let v = &*uncelled(v);
    if let Some(i) = v.as_int() {
        return Some(Value::int(i.checked_neg()?));
    }
    (v.as_num().is_some() || v.as_rat_parts().is_some())
        .then(|| crate::builtins::arith_negate(v.clone()).ok())?
}

/// `a min b` (`min`) or `a max b` of two `Int`s, or of a `Num` and an `Int` or
/// `Num` that are not equal.
// Cost: O(1).
pub(super) fn min_max(min: bool, a: &Value, b: &Value) -> Option<Value> {
    let (a, b) = (&*uncelled(a), &*uncelled(b));
    let first = match (a.as_int(), b.as_int()) {
        (Some(x), Some(y)) => (x <= y) == min,
        _ => {
            let (x, y) = float_pair(a, b)?;
            // (`None` with a NaN.)
            match x.partial_cmp(&y)? {
                std::cmp::Ordering::Equal => return None,
                order => order.is_lt() == min,
            }
        }
    };
    Some(if first { a.clone() } else { b.clone() })
}

/// `a op b` (`+ - *`) with at least one plain Rat: exact with a Rat or Int,
/// in floats with a Num.
// Cost: O(log min(|n|, |d|)), the gcd.
pub(super) fn rat_arith(op: u8, a: &Value, b: &Value) -> Option<Value> {
    let (a, b) = (&*uncelled(a), &*uncelled(b));
    let exact = match op {
        b'+' => RatOp::Add,
        b'-' => RatOp::Sub,
        b'*' => RatOp::Mul,
        _ => return None,
    };
    plain_rat_small(a, b, exact).or_else(|| {
        let (x, y) = float_pair(a, b)?;
        Some(Value::num(match op {
            b'+' => x + y,
            b'-' => x - y,
            _ => x * y,
        }))
    })
}

/// `a cmp b` with at least one plain Rat: exactly against a Rat or Int, in
/// floats against a Num. `None` for any other operands, or a Rat with a zero
/// denominator.
// Cost: O(1).
pub(super) fn rat_cmp(cmp: NumCmp, a: &Value, b: &Value) -> Option<bool> {
    let (a, b) = (&*uncelled(a), &*uncelled(b));
    let Some((an, ad, bn, bd)) = crate::builtins::arith::plain_rat_pair(a, b) else {
        // (Two Nums, or a Num and an Int, are `kv::num_cmp`'s.)
        let rat = |v: &Value| v.as_rat_parts().is_some() || big_rat_float(v).is_some();
        if !rat(a) && !rat(b) {
            return None;
        }
        let (x, y) = float_pair(a, b)?;
        return Some(match cmp {
            NumCmp::Eq => x == y,
            NumCmp::Ne => x != y,
            NumCmp::Lt => x < y,
            NumCmp::Le => x <= y,
            NumCmp::Gt => x > y,
            NumCmp::Ge => x >= y,
        });
    };
    if ad <= 0 || bd <= 0 {
        return None;
    }
    let order = (i128::from(an) * i128::from(bd)).cmp(&(i128::from(bn) * i128::from(ad)));
    Some(match cmp {
        NumCmp::Eq => order.is_eq(),
        NumCmp::Ne => order.is_ne(),
        NumCmp::Lt => order.is_lt(),
        NumCmp::Le => order.is_le(),
        NumCmp::Gt => order.is_gt(),
        NumCmp::Ge => order.is_ge(),
    })
}

/// Two numbers of which at least one is a Num, as Nums. `None` for a Rat with
/// a zero denominator.
// Cost: O(1).
fn float_pair(a: &Value, b: &Value) -> Option<(f64, f64)> {
    let float = |v: &Value| {
        v.as_num().or_else(|| match v.as_rat_parts() {
            Some((n, d)) => (d > 0).then(|| crate::value::rat_to_f64(n, d)),
            None => v.as_int().map(|i| i as f64).or_else(|| big_rat_float(v)),
        })
    };
    (a.as_num().is_some() || b.as_num().is_some())
        .then(|| Some((float(a)?, float(b)?)))
        .flatten()
}

/// A Rat or FatRat of more digits than two `i64`s hold (a long decimal
/// literal), as the Num it is next to a Num. `None` for any other value, or
/// with a zero denominator.
// Cost: O(d), d = its digits.
#[cold]
fn big_rat_float(v: &Value) -> Option<f64> {
    match v.view() {
        ValueView::BigRat(n, d) if !num_traits::Zero::is_zero(d) => {
            Some(crate::value::bigrat_to_f64(n, d))
        }
        _ => None,
    }
}
