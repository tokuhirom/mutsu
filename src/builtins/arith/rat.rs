//! Rational-number and BigNum helper utilities used by arith ops.

use crate::value::{Value, ValueView, make_rat, make_reduced_rat};
use num_bigint::BigInt as NumBigInt;
use num_traits::{Signed, ToPrimitive, Zero};

/// The four Rat operations on `(numerator, denominator)` parts.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum RatOp {
    Add,
    Sub,
    Mul,
    Div,
}

/// The unreduced `(numerator, denominator)` of `a op b` in i128, where every
/// i64 product fits: the one formula `rat_*_checked` and the opcode fast path
/// (`plain_rat_small`) share.
// Cost: O(1).
#[inline]
fn rat_parts(op: RatOp, an: i64, ad: i64, bn: i64, bd: i64) -> (i128, i128) {
    let (an, ad, bn, bd) = (an as i128, ad as i128, bn as i128, bd as i128);
    match op {
        RatOp::Add => (an * bd + bn * ad, ad * bd),
        RatOp::Sub => (an * bd - bn * ad, ad * bd),
        RatOp::Mul => (an * bn, ad * bd),
        RatOp::Div => (an * bd, ad * bn),
    }
}

/// Perform Rat addition with overflow detection.
/// Returns Num if the result's denominator would exceed i64 range.
pub(crate) fn rat_add_checked(an: i64, ad: i64, bn: i64, bd: i64) -> Value {
    let (n, d) = rat_parts(RatOp::Add, an, ad, bn, bd);
    rat_from_i128_or_num(n, d)
}

/// Perform Rat subtraction with overflow detection.
pub(crate) fn rat_sub_checked(an: i64, ad: i64, bn: i64, bd: i64) -> Value {
    let (n, d) = rat_parts(RatOp::Sub, an, ad, bn, bd);
    rat_from_i128_or_num(n, d)
}

/// `left op right` for a plain `Rat`/`Int` pair (at least one `Rat`, see
/// [`plain_rat_pair`]; or two `Int`s for `Div`) whose unreduced result parts fit an i64 `Rat`: the
/// value `rat_*_checked` returns for it. `None` for anything else, including
/// a zero divisor and a result that does not fit, whose `BigRat`/`Num`
/// degradation consults `$*RAT-OVERFLOW` and so stays on the general path.
// Cost: O(log min(|n|, |d|)), the gcd.
pub(crate) fn plain_rat_small(left: &Value, right: &Value, op: RatOp) -> Option<Value> {
    // `Int / Int` is a Rat too (`arith_div` hands it to `rat_div_checked`).
    let (an, ad, bn, bd) = match (plain_rat_pair(left, right), op) {
        (Some(parts), _) => parts,
        (None, RatOp::Div) => match (left.as_int(), right.as_int()) {
            (Some(a), Some(b)) => (a, 1, b, 1),
            _ => return None,
        },
        (None, _) => return None,
    };
    // Finite operands are in lowest terms with a positive denominator (every
    // `Rat` is built through `make_rat`): the result's parts come out reduced
    // without a gcd of the full products (#19312).
    if ad > 0
        && bd > 0
        && let Some((n, d)) = reduced_rat_op(op, an, ad, bn, bd)
    {
        return Some(make_reduced_rat(n, d));
    }
    let (n, d) = rat_parts(op, an, ad, bn, bd);
    if d == 0 {
        return None;
    }
    let (n64, d64) = (i64::try_from(n).ok()?, i64::try_from(d).ok()?);
    (n64 != i64::MIN && d64 != i64::MIN).then(|| make_rat(n64, d64))
}

/// The `(numerator, denominator)` parts of two operands that are each a plain
/// `Rat` or `Int`, at least one of them a `Rat`: the pair the general arithmetic
/// path ends up handing to `rat_*_checked` after its Range, Duration, Complex
/// and BigRat checks, none of which applies to it.
// Cost: O(1).
pub(crate) fn plain_rat_pair(left: &Value, right: &Value) -> Option<(i64, i64, i64, i64)> {
    // Tag probes: no `view()` of either operand.
    let parts = |v: &Value| match v.as_rat_parts() {
        Some((n, d)) => Some((n, d, true)),
        None => v.as_int().map(|n| (n, 1, false)),
    };
    let (an, ad, a_rat) = parts(left)?;
    let (bn, bd, b_rat) = parts(right)?;
    (a_rat || b_rat).then_some((an, ad, bn, bd))
}

/// `a op b` for two `Rat`/`Int` operands in lowest terms with positive
/// denominators (`an/ad`, `bn/bd`), as reduced `(numerator, denominator)`
/// parts with a positive denominator, by the textbook formulas that keep
/// intermediate values small and need no gcd of the full products (Knuth,
/// TAOCP 4.5.1):
///
/// - `+`/`-`: with `g = gcd(ad, bd)`, `t = an·(bd/g) ± bn·(ad/g)` and
///   `g2 = gcd(t, g)`, the result is `(t/g2) / ((ad/g)·(bd/g2))`. An `Int`
///   operand (`bd == 1`) makes `g` 1, and `gcd(an ± bn·ad, ad) = 1`.
/// - `*`: with `g1 = gcd(an, bd)` and `g2 = gcd(bn, ad)`, the result is
///   `((an/g1)·(bn/g2)) / ((ad/g2)·(bd/g1))`.
/// - `/`: `*` by `bd/bn`, its sign moved to the numerator.
///
/// `None` when a part overflows i64 (or would be `i64::MIN`), or for a zero
/// divisor: the caller takes the general path.
// Cost: O(log min) for each gcd taken; none for an `Int` operand of `+`/`-`.
fn reduced_rat_op(op: RatOp, an: i64, ad: i64, bn: i64, bd: i64) -> Option<(i64, i64)> {
    let (n, d) = match op {
        RatOp::Add | RatOp::Sub => {
            let bn = if op == RatOp::Sub {
                bn.checked_neg()?
            } else {
                bn
            };
            if bd == 1 {
                (an.checked_add(bn.checked_mul(ad)?)?, ad)
            } else if ad == 1 {
                (an.checked_mul(bd)?.checked_add(bn)?, bd)
            } else {
                let g = gcd_pos(ad, bd);
                let t = an
                    .checked_mul(bd / g)?
                    .checked_add(bn.checked_mul(ad / g)?)?;
                let g2 = if g == 1 {
                    1
                } else {
                    gcd_pos(t.checked_abs()?, g)
                };
                (t / g2, (ad / g).checked_mul(bd / g2)?)
            }
        }
        RatOp::Mul => reduced_rat_mul(an, ad, bn, bd)?,
        RatOp::Div => {
            if bn == 0 {
                return None;
            }
            let (num, den) = if bn < 0 {
                (bd.checked_neg()?, bn.checked_neg()?)
            } else {
                (bd, bn)
            };
            reduced_rat_mul(an, ad, num, den)?
        }
    };
    (n != i64::MIN).then_some((n, d))
}

/// `a op b` for two small-`Rat` operands in lowest terms with positive
/// denominators (an `Int` is `n/1`), as [`plain_rat_small`] computes it when
/// the reduced parts fit: the loop kernels' `Rat` arithmetic (ADR-22521 D3).
/// `None` when they do not fit, so the caller takes the general path.
// Cost: as `reduced_rat_op`.
#[cfg(feature = "jit")]
pub(crate) fn kernel_rat_parts(
    op: RatOp,
    an: i64,
    ad: i64,
    bn: i64,
    bd: i64,
) -> Option<(i64, i64)> {
    (ad > 0 && bd > 0)
        .then(|| reduced_rat_op(op, an, ad, bn, bd))
        .flatten()
}

/// The `*` arm of [`reduced_rat_op`]; `bd` is positive.
// Cost: up to two gcds.
fn reduced_rat_mul(an: i64, ad: i64, bn: i64, bd: i64) -> Option<(i64, i64)> {
    let g1 = if bd == 1 {
        1
    } else {
        gcd_pos(an.checked_abs()?, bd)
    };
    let g2 = if ad == 1 {
        1
    } else {
        gcd_pos(bn.checked_abs()?, ad)
    };
    let n = (an / g1).checked_mul(bn / g2)?;
    let d = (ad / g2).checked_mul(bd / g1)?;
    // `0 * x` is `0/1`, as `make_rat` reduces it.
    Some(if n == 0 { (0, 1) } else { (n, d) })
}

/// `gcd(a, b)` of a non-negative `a` and a positive `b`.
// Cost: O(log min(a, b)).
#[inline]
fn gcd_pos(mut a: i64, mut b: i64) -> i64 {
    while a != 0 {
        let t = b % a;
        b = a;
        a = t;
    }
    b
}

/// Perform Rat multiplication with overflow detection.
pub(crate) fn rat_mul_checked(an: i64, ad: i64, bn: i64, bd: i64) -> Value {
    let (n, d) = rat_parts(RatOp::Mul, an, ad, bn, bd);
    rat_from_i128_or_num(n, d)
}

/// Perform Rat division with overflow detection.
pub(crate) fn rat_div_checked(an: i64, ad: i64, bn: i64, bd: i64) -> Value {
    let (n, d) = rat_parts(RatOp::Div, an, ad, bn, bd);
    rat_from_i128_or_num(n, d)
}

/// Convert i128 numerator/denominator to a Rat/BigRat, or Num only when the
/// DENOMINATOR itself (after GCD reduction) exceeds uint64 range.
///
/// A large NUMERATOR alone (the common case: `9223372036854775807 + 0.1`,
/// where the sum's integer part exceeds i64::MAX but the denominator stays a
/// small 10) must NOT degrade to a lossy `Num` — real Rakudo's `Rat` keeps an
/// arbitrary-precision numerator with a small denominator exactly (`.WHAT`
/// still reports `Rat`; mutsu represents that as `BigRat`, which prints
/// identically). Delegates to `make_big_rat_arith`, which already implements
/// this exact distinction for the BigRat-based arithmetic path — this
/// function previously duplicated (and got wrong) the same GCD+overflow
/// logic for the plain-Rat i128 fast path.
// Cost: O(log min(|n|, |d|)) for i64-sized parts; the BigInt path otherwise.
pub(crate) fn rat_from_i128_or_num(n: i128, d: i128) -> Value {
    // Parts that fit in i64 reduce to an i64 Rat whatever their gcd, so the
    // i64 reduction gives the BigInt path's answer without its two heap
    // integers. `i64::MIN` is left to that path: negating it to make the
    // denominator positive would overflow.
    if d != 0
        && let (Ok(n64), Ok(d64)) = (i64::try_from(n), i64::try_from(d))
        && n64 != i64::MIN
        && d64 != i64::MIN
    {
        return make_rat(n64, d64);
    }
    crate::value::make_big_rat_arith(NumBigInt::from(n), NumBigInt::from(d))
}

/// `an/ad OP bn/bd` on big parts, as a FatRat (`fat`) or an arithmetic Rat
/// (`make_big_rat_arith`'s Num/FatRat overflow rule). Operands in lowest
/// terms with positive denominators, as every value's parts are, reduce on
/// the operands rather than on the products (#22603); anything else (a zero
/// denominator, a division by zero) takes the textbook formula and its
/// reduction.
// Cost: two gcds of operand-sized numbers, plus the products.
pub(crate) fn big_rat_op_value(
    op: RatOp,
    (an, ad): (NumBigInt, NumBigInt),
    (bn, bd): (NumBigInt, NumBigInt),
    fat: bool,
) -> Value {
    use crate::value::big_rat_ops::{BigRatOp, reduced_big_rat_op};
    let big_op = match op {
        RatOp::Add => BigRatOp::Add,
        RatOp::Sub => BigRatOp::Sub,
        RatOp::Mul => BigRatOp::Mul,
        RatOp::Div => BigRatOp::Div,
    };
    if let Some((n, d)) = reduced_big_rat_op(big_op, &an, &ad, &bn, &bd) {
        return if fat {
            crate::value::make_big_fat_rat_reduced(n, d)
        } else {
            crate::value::make_big_rat_arith_reduced(n, d)
        };
    }
    let (n, d) = match op {
        RatOp::Add => (&an * &bd + &bn * &ad, ad * bd),
        RatOp::Sub => (&an * &bd - &bn * &ad, ad * bd),
        RatOp::Mul => (an * bn, ad * bd),
        RatOp::Div => (an * bd, ad * bn),
    };
    if fat {
        crate::value::make_big_fat_rat(n, d)
    } else {
        crate::value::make_big_rat_arith(n, d)
    }
}

/// Check if arbitrary-precision rational arithmetic is needed: at least one
/// operand requires BigInt precision (BigRat, BigInt, or FatRat) AND at least
/// one operand is rational (Rat/FatRat/BigRat). Plain Rat-vs-Rat operations use
/// the i128-based overflow-to-Num path instead.
pub(crate) fn needs_bigrat_path(l: &Value, r: &Value) -> bool {
    let has_big = matches!(l.view(), ValueView::BigRat(_, _) | ValueView::BigInt(_))
        || matches!(r.view(), ValueView::BigRat(_, _) | ValueView::BigInt(_));
    let has_fat_rat =
        matches!(l.view(), ValueView::FatRat(_, _)) || matches!(r.view(), ValueView::FatRat(_, _));
    let has_rat = matches!(
        l.view(),
        ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _)
    ) || matches!(
        r.view(),
        ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _)
    );
    (has_big || has_fat_rat) && has_rat
}

/// Check if a value should be treated as FatRat for arithmetic.
/// This includes FatRat and BigRat values carrying the FatRat flag. The flag
/// is authoritative: a big-denominator `BigRat` without it is a plain `Rat`
/// (a long decimal literal such as `0.1234567890123456789012345`, or
/// `Str.Numeric` of one), and arithmetic on it degrades to `Num` through
/// `make_big_rat_arith` like any other Rat whose denominator overflows u64.
pub(crate) fn is_fat_rat_like(v: &Value) -> bool {
    match v.view() {
        ValueView::FatRat(_, _) => true,
        ValueView::BigRat(_, _) => v.is_bigfatrat(),
        _ => false,
    }
}

/// Safely convert a BigInt ratio to f64, handling cases where both
/// numerator and denominator are too large for f64 individually.
pub(crate) fn bigint_ratio_to_f64(n: &NumBigInt, d: &NumBigInt) -> f64 {
    if d.is_zero() {
        if n.is_zero() {
            return f64::NAN;
        }
        return if n.is_negative() {
            f64::NEG_INFINITY
        } else {
            f64::INFINITY
        };
    }
    // Try direct conversion first
    if let (Some(nf), Some(df)) = (n.to_f64(), d.to_f64())
        && nf.is_finite()
        && df.is_finite()
        && df != 0.0
    {
        return nf / df;
    }
    // For very large numbers, use scaled division
    let sign = n.is_negative() ^ d.is_negative();
    let na = n.abs();
    let da = d.abs();
    // Scale to get enough precision
    let scaled = &na * NumBigInt::from(10u64).pow(20);
    let div = &scaled / &da;
    let val = div.to_f64().unwrap_or(0.0) / 1e20;
    if sign { -val } else { val }
}

/// Floored modulo for f64: result has the same sign as the divisor.
pub(crate) fn float_mod_floor(a: f64, b: f64) -> f64 {
    // Rakudo's `Num` modulus is `$a - floor($a / $b) * $b`, so the rounding of
    // the quotient and of the product shows (`1e0 % 0.3`), and an infinite
    // divisor gives `NaN` (`3e0 % Inf`) where `fmod` would give the dividend.
    a - (a / b).floor() * b
}

pub(crate) fn as_bigint(value: &Value) -> Option<NumBigInt> {
    match value.view() {
        ValueView::Int(i) => Some(NumBigInt::from(i)),
        ValueView::BigInt(i) => Some((**i).clone()),
        _ => None,
    }
}

/// An integer operand borrowed for a big-integer binary op: a `BigInt` lends
/// its magnitude straight out of the `Arc`, an `Int` is widened into a small
/// owned temporary.
enum IntOperand<'a> {
    Borrowed(&'a NumBigInt),
    Owned(NumBigInt),
}

impl IntOperand<'_> {
    #[inline]
    fn get(&self) -> &NumBigInt {
        match self {
            IntOperand::Borrowed(b) => b,
            IntOperand::Owned(o) => o,
        }
    }
}

#[inline]
fn int_operand<'a>(view: &'a ValueView<'a>) -> Option<IntOperand<'a>> {
    match view {
        ValueView::Int(i) => Some(IntOperand::Owned(NumBigInt::from(*i))),
        ValueView::BigInt(b) => Some(IntOperand::Borrowed(b.as_ref())),
        _ => None,
    }
}

/// Apply `op` to two integer operands, at least one of which is a big integer,
/// **without deep-cloning either magnitude**.
///
/// Reading the operands with [`as_bigint`] instead costs an allocation plus a
/// full limb-vector memcpy per operand; for a multi-thousand-digit operand that
/// is more work than the arithmetic itself (callgrind on the growing-Fibonacci
/// loop of `news/2026-09/bigint-arith-borrowed-operands.md`: `as_bigint`
/// 4.5% of total instructions against 3.4% for the addition proper). Borrowing
/// leaves only the one result buffer `num-bigint` allocates anyway.
///
/// Returns `None` when the pair is not "integers with at least one big" — the
/// caller then falls through to the rational/float paths, exactly as the
/// `as_bigint` guard it replaces did.
pub(crate) fn big_int_binop(
    left: &Value,
    right: &Value,
    op: impl FnOnce(&NumBigInt, &NumBigInt) -> NumBigInt,
) -> Option<Value> {
    // Tag probes first: a pair with no big integer (two Rats, say) pays no
    // `view()`.
    if !left.is_big_int() && !right.is_big_int() {
        return None;
    }
    let (lv, rv) = (left.view(), right.view());
    let (a, b) = (int_operand(&lv)?, int_operand(&rv)?);
    Some(Value::from_bigint(op(a.get(), b.get())))
}

/// `left + right` for a big-integer pair, or `None` when the operands are not
/// two integers with at least one big. See [`big_int_binop`].
pub(crate) fn big_int_add(left: &Value, right: &Value) -> Option<Value> {
    big_int_binop(left, right, |a, b| a + b)
}

/// `left - right` for a big-integer pair. See [`big_int_add`].
pub(crate) fn big_int_sub(left: &Value, right: &Value) -> Option<Value> {
    big_int_binop(left, right, |a, b| a - b)
}

/// `left * right` for a big-integer pair. See [`big_int_add`].
pub(crate) fn big_int_mul(left: &Value, right: &Value) -> Option<Value> {
    big_int_binop(left, right, |a, b| a * b)
}

pub(crate) fn to_big_rat_parts(value: &Value) -> Option<(NumBigInt, NumBigInt)> {
    match value.view() {
        ValueView::Int(i) => Some((NumBigInt::from(i), NumBigInt::from(1))),
        ValueView::BigInt(i) => Some(((**i).clone(), NumBigInt::from(1))),
        ValueView::Rat(n, d) | ValueView::FatRat(n, d) => {
            Some((NumBigInt::from(n), NumBigInt::from(d)))
        }
        ValueView::BigRat(n, d) => Some((n.clone(), d.clone())),
        _ => None,
    }
}

pub(crate) fn make_fat_rat(num: i64, den: i64) -> Value {
    let r = make_rat(num, den);
    if let ValueView::Rat(n, d) = r.view() {
        return Value::fat_rat_raw(n, d);
    }
    r
}

/// Coerce a Real value to a Rational, matching Rakudo's Duration which always
/// stores its seconds as a Rat. Integers become exact Rats; existing rationals
/// are kept; Inf/NaN map to the degenerate Rats `1/0`/`0/0`; floats use the
/// standard epsilon conversion.
pub(crate) fn real_to_rat(v: &Value) -> Value {
    match v.view() {
        ValueView::Rat(..) | ValueView::BigRat(..) | ValueView::FatRat(..) => v.clone(),
        ValueView::Int(i) => crate::value::make_rat(i, 1),
        ValueView::Bool(b) => crate::value::make_rat(b as i64, 1),
        // Preserve large integers exactly as a (big) Rat with denominator 1.
        ValueView::BigInt(b) => crate::value::make_big_rat_arith((**b).clone(), NumBigInt::from(1)),
        ValueView::Num(f) => {
            if f.is_nan() {
                Value::rat_raw(0, 0)
            } else if f.is_infinite() {
                if f > 0.0 {
                    Value::rat_raw(1, 0)
                } else {
                    Value::rat_raw(-1, 0)
                }
            } else {
                crate::builtins::num_to_rat_with_epsilon(f, 1e-6)
            }
        }
        // Anything else (e.g. Str, allomorphs): fall back through f64.
        _ => {
            let f = crate::runtime::to_float_value(v).unwrap_or(0.0);
            if f.is_nan() {
                Value::rat_raw(0, 0)
            } else if f.is_infinite() {
                if f > 0.0 {
                    Value::rat_raw(1, 0)
                } else {
                    Value::rat_raw(-1, 0)
                }
            } else {
                crate::builtins::num_to_rat_with_epsilon(f, 1e-6)
            }
        }
    }
}

/// Extract exact `(numerator, denominator)` i128 parts of a Real value, or `None`
/// when the value is inexact (Num/Complex) or too large to fit i128. Used to keep
/// `.round($scale)` exact when both operands are integers/rationals.
fn exact_rat_parts_i128(v: &ValueView<'_>) -> Option<(i128, i128)> {
    match v {
        ValueView::Int(i) => Some((*i as i128, 1)),
        ValueView::BigInt(bi) => bi.to_i128().map(|n| (n, 1)),
        ValueView::Rat(n, d) | ValueView::FatRat(n, d) if *d != 0 => Some((*n as i128, *d as i128)),
        ValueView::BigRat(n, d) => {
            let (n, d) = (n.to_i128()?, d.to_i128()?);
            (d != 0).then_some((n, d))
        }
        _ => None,
    }
}

/// Whether a Real value is an integer type (so `.round($scale)` yields an Int
/// rather than a Rat).
fn is_integer_scale(v: &ValueView<'_>) -> bool {
    matches!(v, ValueView::Int(_) | ValueView::BigInt(_))
}

fn value_from_i128(n: i128) -> Value {
    match i64::try_from(n) {
        Ok(i) => Value::int(i),
        Err(_) => Value::bigint(NumBigInt::from(n)),
    }
}

/// Exact `(self / $scale + 1/2).floor * $scale` per Rakudo's `Real.round(Real)`,
/// staying in exact Int/Rat arithmetic. The result's type is that of
/// `Int * $scale`: an Int scale gives an Int, a `FatRat` scale a `FatRat`, any
/// other rational scale a `Rat`. Returns `None` when either operand is
/// inexact (Num/Complex), the scale is zero, or i128 overflow would occur — the
/// caller then falls back to the f64 path.
pub(crate) fn exact_round_scaled(target: &Value, scale: &Value) -> Option<Value> {
    // Fast path: exact i128 arithmetic. On any i128 overflow (large Ints, e.g.
    // `(17**1500).round(10)`), this yields `None` via the `checked_*` ops, and we
    // retry with the BigInt path below rather than degrading to a lossy f64
    // round (a huge BigInt numifies to `Inf`, so the scaled round returned `Inf`).
    if let Some(v) = exact_round_scaled_i128(target, scale) {
        return Some(v);
    }
    exact_round_scaled_bigint(target, scale)
}

fn exact_round_scaled_i128(target: &Value, scale: &Value) -> Option<Value> {
    let (sn, sd) = exact_rat_parts_i128(&scale.view())?;
    if sn == 0 {
        return None;
    }
    // A Num target: Rakudo computes `(x / $scale + 1/2).floor` in floating
    // point (`Num / Rat` is a Num) and then `Int * $scale`, so the result is
    // still an exact Int/Rat -- `round(0.34567e0, 0.001)` is the Rat 0.346.
    if let ValueView::Num(x) = target.view() {
        let q = (x / (sn as f64 / sd as f64) + 0.5).floor();
        if !q.is_finite() || q.abs() >= 1e30 {
            return None;
        }
        return int_times_scale(q as i128, scale, sn, sd);
    }
    let (tn, td) = exact_rat_parts_i128(&target.view())?;
    // r = self/scale + 1/2 = (2*tn*sd + td*sn) / (2*td*sn)
    let num = tn
        .checked_mul(sd)?
        .checked_mul(2)?
        .checked_add(td.checked_mul(sn)?)?;
    let mut den = td.checked_mul(sn)?.checked_mul(2)?;
    let mut num = num;
    if den < 0 {
        num = num.checked_neg()?;
        den = den.checked_neg()?;
    }
    // floor(num/den) with den > 0
    int_times_scale(num.div_euclid(den), scale, sn, sd)
}

/// `floor_q * scale` as Rakudo's `Int * Real` types it: an Int scale gives an
/// Int, a `FatRat` scale a `FatRat`, any other rational scale a `Rat`.
fn int_times_scale(floor_q: i128, scale: &Value, sn: i128, sd: i128) -> Option<Value> {
    let rn = floor_q.checked_mul(sn)?;
    if is_integer_scale(&scale.view()) {
        // sd == 1 for an integer scale, so the result is an exact integer.
        Some(value_from_i128(rn.checked_div(sd)?))
    } else if is_fat_rat_like(scale) {
        // `Int * FatRat` is a FatRat: the result keeps the scale's type.
        Some(crate::value::make_big_fat_rat(
            NumBigInt::from(rn),
            NumBigInt::from(sd),
        ))
    } else {
        Some(rat_from_i128_or_num(rn, sd))
    }
}

/// BigInt-precision `round($scale)` for rational targets/scales that overflow
/// the i128 fast path. Mirrors `exact_round_scaled_i128` exactly, using
/// arbitrary-precision arithmetic so `(17**1500).round(10)` stays exact.
fn exact_round_scaled_bigint(target: &Value, scale: &Value) -> Option<Value> {
    use num_integer::Integer;
    let (tn, td) = to_big_rat_parts(target)?;
    let (sn, sd) = to_big_rat_parts(scale)?;
    if sn.is_zero() {
        return None;
    }
    let two = NumBigInt::from(2);
    // r = self/scale + 1/2 = (2*tn*sd + td*sn) / (2*td*sn)
    let mut num = &two * &tn * &sd + &td * &sn;
    let mut den = &td * &sn * &two;
    if den.is_negative() {
        num = -num;
        den = -den;
    }
    // floor(num/den) with den > 0
    let floor_q = num.div_floor(&den);
    // result = floor_q * scale = floor_q * sn / sd
    let rn = floor_q * &sn;
    if is_integer_scale(&scale.view()) {
        // sd == 1 for an integer scale, so the result is an exact integer.
        Some(Value::from_bigint(rn / &sd))
    } else if is_fat_rat_like(scale) {
        // `Int * FatRat` is a FatRat, which never degrades to Num: rounding to
        // `FatRat.new(1, 10**40)` keeps all forty digits.
        Some(crate::value::make_big_fat_rat(rn, sd))
    } else {
        Some(crate::value::make_big_rat_arith(rn, sd))
    }
}
