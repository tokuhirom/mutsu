//! Multiplication, division, and modulo arithmetic operators.

use super::is_complex;
use super::range::range_arith;
use super::rat::{
    as_bigint, big_int_mul, float_mod_floor, is_fat_rat_like, make_fat_rat, needs_bigrat_path,
    plain_rat_pair, rat_mul_checked, real_to_rat, to_big_rat_parts,
};
use super::temporal::{
    instance_duration_raw_value, instance_instant_raw, is_duration, make_duration_from_value,
};
use crate::value::{
    RuntimeError, Value, ValueView, make_big_fat_rat, make_big_rat_arith, make_rat,
};
use num_bigint::BigInt as NumBigInt;
use num_traits::{Signed, Zero};

pub(crate) fn arith_mul(left: Value, right: Value) -> Value {
    let (left, right) = (left.into_deref(), right.into_deref());
    // Fast path: a pair of plain integers with at least one big operand — see
    // the matching note in `arith_add`; no Range/Duration guard below applies.
    // A machine-word pair first, as in `arith_add`.
    if let (Some(a), Some(b)) = (left.as_int(), right.as_int())
        && let Some(product) = a.checked_mul(b)
    {
        return Value::int(product);
    }
    if let Some(product) = big_int_mul(&left, &right) {
        return product;
    }
    // Fast path: Rat * Rat or Rat * Int, which the checks below only reach
    // after cloning both operands for the Range/Mixin probes.
    if let Some((an, ad, bn, bd)) = plain_rat_pair(&left, &right) {
        return rat_mul_checked(an, ad, bn, bd);
    }
    // Range * Numeric: scale both bounds, preserving exclusivity
    if let Some(range) =
        range_arith(&left, &right, &arith_mul).or_else(|| range_arith(&right, &left, &arith_mul))
    {
        return range;
    }
    let (l, r) = crate::runtime::coerce_numeric(left, right);
    if matches!(l.view(), ValueView::Complex(_, _)) || matches!(r.view(), ValueView::Complex(_, _))
    {
        let (ar, ai) = crate::runtime::to_complex_parts(&l).unwrap_or((0.0, 0.0));
        let (br, bi) = crate::runtime::to_complex_parts(&r).unwrap_or((0.0, 0.0));
        // A `Real` factor scales both parts (`2 * <1-0i>` is `<2-0i>`).
        match (is_complex(&l), is_complex(&r)) {
            (true, false) => Value::complex(ar * br, ai * br),
            (false, true) => Value::complex(ar * br, ar * bi),
            _ => Value::complex(ar * br - ai * bi, ar * bi + ai * br),
        }
    } else if let Some(product) = big_int_mul(&l, &r) {
        product
    } else if let (Some((an, ad)), Some((bn, bd))) = (to_big_rat_parts(&l), to_big_rat_parts(&r))
        && needs_bigrat_path(&l, &r)
    {
        let has_fat_rat = is_fat_rat_like(&l) || is_fat_rat_like(&r);
        let result =
            super::rat::big_rat_op_value(super::rat::RatOp::Mul, (an, ad), (bn, bd), has_fat_rat);
        match result.view() {
            ValueView::Rat(n, d) if has_fat_rat => Value::fat_rat_raw(n, d),
            _ => result,
        }
    } else if let (Some((an, ad)), Some((bn, bd))) = (
        crate::runtime::to_rat_parts(&l),
        crate::runtime::to_rat_parts(&r),
    ) {
        let has_rat = matches!(l.view(), ValueView::Rat(_, _) | ValueView::FatRat(_, _))
            || matches!(r.view(), ValueView::Rat(_, _) | ValueView::FatRat(_, _));
        let has_fat_rat = is_fat_rat_like(&l) || is_fat_rat_like(&r);
        if has_rat {
            if has_fat_rat {
                let n = an * bn;
                let d = ad * bd;
                make_fat_rat(n, d)
            } else {
                rat_mul_checked(an, ad, bn, bd)
            }
        } else {
            match (l.view(), r.view()) {
                (ValueView::Int(a), ValueView::Int(b)) => {
                    if let Some(product) = a.checked_mul(b) {
                        Value::int(product)
                    } else {
                        Value::bigint(NumBigInt::from(a) * NumBigInt::from(b))
                    }
                }
                (ValueView::Num(a), ValueView::Num(b)) => Value::num(a * b),
                (ValueView::Int(a), ValueView::Num(b)) => Value::num(a as f64 * b),
                (ValueView::Num(a), ValueView::Int(b)) => Value::num(a * b as f64),
                _ => Value::int(0),
            }
        }
    } else {
        // When mixing Num with Rat, convert to float
        let lf = crate::runtime::to_float_value(&l);
        let rf = crate::runtime::to_float_value(&r);
        if let (Some(a), Some(b)) = (lf, rf) {
            Value::num(a * b)
        } else {
            match (l.view(), r.view()) {
                (ValueView::Int(a), ValueView::Int(b)) => {
                    if let Some(product) = a.checked_mul(b) {
                        Value::int(product)
                    } else {
                        Value::bigint(NumBigInt::from(a) * NumBigInt::from(b))
                    }
                }
                (ValueView::Num(a), ValueView::Num(b)) => Value::num(a * b),
                (ValueView::Int(a), ValueView::Num(b)) => Value::num(a as f64 * b),
                (ValueView::Num(a), ValueView::Int(b)) => Value::num(a * b as f64),
                _ => Value::int(0),
            }
        }
    }
}

pub(crate) fn arith_div(left: Value, right: Value) -> Result<Value, RuntimeError> {
    let (left, right) = (left.into_deref(), right.into_deref());
    // Range / Numeric: scale both bounds down
    let div_endpoint = |a: Value, b: Value| {
        arith_div(a, b).unwrap_or_else(|_| RuntimeError::divide_by_zero_failure(None, None))
    };
    if let Some(range) = range_arith(&left, &right, &div_endpoint) {
        return Ok(range);
    }
    let (l, r) = crate::runtime::coerce_numeric(left, right);
    if matches!(l.view(), ValueView::Complex(_, _)) || matches!(r.view(), ValueView::Complex(_, _))
    {
        let (ar, ai) = crate::runtime::to_complex_parts(&l).unwrap_or((0.0, 0.0));
        let (br, bi) = crate::runtime::to_complex_parts(&r).unwrap_or((0.0, 0.0));
        if !is_complex(&r) {
            if br == 0.0 {
                return Err(RuntimeError::numeric_divide_by_zero());
            }
            return Ok(Value::complex(ar / br, ai / br));
        }
        // A zero `Complex` divisor gives `<NaN+NaN\i>`, not an exception.
        let denom = br * br + bi * bi;
        Ok(Value::complex(
            (ar * br + ai * bi) / denom,
            (ai * br - ar * bi) / denom,
        ))
    } else {
        // When mixing Num with Rat/FatRat, convert to float
        let has_num =
            matches!(l.view(), ValueView::Num(_)) || matches!(r.view(), ValueView::Num(_));
        let is_rat = |v: &Value| {
            matches!(
                v.view(),
                ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _)
            )
        };
        if has_num && (is_rat(&l) || is_rat(&r)) {
            let lf = crate::runtime::to_float_value(&l).unwrap_or(0.0);
            let rf = crate::runtime::to_float_value(&r).unwrap_or(1.0);
            if rf == 0.0 {
                return Ok(RuntimeError::divide_by_zero_failure(None, None));
            }
            return Ok(Value::num(lf / rf));
        }
        let has_fat_rat = is_fat_rat_like(&l) || is_fat_rat_like(&r);
        let has_big_rat = matches!(l.view(), ValueView::BigRat(_, _))
            || matches!(r.view(), ValueView::BigRat(_, _));
        // A plain (i64-based) Rat divided by a BigInt (a value that does not fit
        // in i64) also needs the exact big-rational path: the i64 rat_div_checked
        // below cannot represent the operand, and to_rat_parts of the BigInt
        // returns None, so without this the pair falls through to `Value::int(0)`.
        // make_big_rat_arith degrades to Num when the denominator exceeds u64,
        // matching Rakudo (`42.5 / 9999999999999999999` is `4.25e-18`, a Num).
        let rat_over_bigint = (matches!(l.view(), ValueView::Rat(_, _))
            && matches!(r.view(), ValueView::BigInt(_)))
            || (matches!(l.view(), ValueView::BigInt(_))
                && matches!(r.view(), ValueView::Rat(_, _)));
        if (has_fat_rat || has_big_rat || rat_over_bigint)
            && let (Some((an, ad)), Some((bn, bd))) = (to_big_rat_parts(&l), to_big_rat_parts(&r))
        {
            let result = super::rat::big_rat_op_value(
                super::rat::RatOp::Div,
                (an, ad),
                (bn, bd),
                has_fat_rat,
            );
            return Ok(
                if let ValueView::Rat(n, d) = result.view()
                    && has_fat_rat
                {
                    Value::fat_rat_raw(n, d)
                } else {
                    result
                },
            );
        }
        if (matches!(l.view(), ValueView::BigInt(_)) || matches!(r.view(), ValueView::BigInt(_)))
            && let (Some(a), Some(b)) = (as_bigint(&l), as_bigint(&r))
        {
            if b.is_zero() {
                // Refused when it is used, as `5 / 0` is.
                return Ok(make_rat(if a.is_negative() { -1 } else { 1 }, 0));
            }
            // `/` on integers always yields a Rat, even when it divides evenly:
            // `555…555 / 5` is `Rat 111…111/1`, not an Int. Collapsing an
            // exact big quotient to a BigInt here lost the Rat-ness (its
            // `.WHAT` became `Int` and `.raku` dropped the trailing `.0`).
            return Ok(make_big_rat_arith(a, b));
        }
        if let (Some((an, ad)), Some((bn, bd))) = (
            crate::runtime::to_rat_parts(&l),
            crate::runtime::to_rat_parts(&r),
        ) {
            let has_rat = matches!(l.view(), ValueView::Rat(_, _) | ValueView::FatRat(_, _))
                || matches!(r.view(), ValueView::Rat(_, _) | ValueView::FatRat(_, _));
            let has_fat_rat = is_fat_rat_like(&l) || is_fat_rat_like(&r);
            if has_rat || matches!((l.view(), r.view()), (ValueView::Int(_), ValueView::Int(_))) {
                return Ok(if has_fat_rat {
                    if let (Some(n), Some(d)) = (an.checked_mul(bd), ad.checked_mul(bn)) {
                        make_fat_rat(n, d)
                    } else {
                        let n = NumBigInt::from(an) * NumBigInt::from(bd);
                        let d = NumBigInt::from(ad) * NumBigInt::from(bn);
                        let result = make_big_fat_rat(n, d);
                        if let ValueView::Rat(n, d) = result.view() {
                            Value::fat_rat_raw(n, d)
                        } else {
                            result
                        }
                    }
                } else {
                    super::rat::rat_div_checked(an, ad, bn, bd)
                });
            }
        }
        Ok(match (l.view(), r.view()) {
            (ValueView::Num(a), ValueView::Num(0.0)) => {
                return Ok(RuntimeError::divide_by_zero_failure(
                    Some(Value::num(a)),
                    Some("/"),
                ));
            }
            (ValueView::Int(a), ValueView::Num(0.0)) => {
                return Ok(RuntimeError::divide_by_zero_failure(
                    Some(Value::int(a)),
                    Some("/"),
                ));
            }
            (ValueView::Num(_), ValueView::Int(0)) => {
                return Ok(RuntimeError::divide_by_zero_failure(
                    Some(l.clone()),
                    Some("/"),
                ));
            }
            (ValueView::Num(a), ValueView::Num(b)) => Value::num(a / b),
            (ValueView::Int(a), ValueView::Num(b)) => Value::num(a as f64 / b),
            (ValueView::Num(a), ValueView::Int(b)) => Value::num(a / b as f64),
            (ValueView::Num(a), ValueView::BigInt(b)) => {
                let bf =
                    crate::runtime::to_float_value(&Value::bigint_arc(b.clone())).unwrap_or(1.0);
                if bf == 0.0 {
                    return Ok(RuntimeError::divide_by_zero_failure(
                        Some(Value::num(a)),
                        Some("/"),
                    ));
                }
                Value::num(a / bf)
            }
            (ValueView::BigInt(a), ValueView::Num(b)) => {
                if b == 0.0 {
                    return Ok(RuntimeError::divide_by_zero_failure(
                        Some(Value::bigint_arc(a.clone())),
                        Some("/"),
                    ));
                }
                let af =
                    crate::runtime::to_float_value(&Value::bigint_arc(a.clone())).unwrap_or(0.0);
                Value::num(af / b)
            }
            _ => Value::int(0),
        })
    }
}

/// `$a mod $b`. Rakudo's `mod` differs from `%` unless both are `Int`s: it is
/// `$a - ($a div $b) * $b`, whose `div` coerces both to `Int` first, so
/// `7 mod 2.5` is `-0.5` where `7 % 2.5` is the floored `2` (#14119), and
/// `7.9 mod 0.5` divides by zero (#25853). Text counts as the number it names.
// Cost: as `arith_mod`.
pub(crate) fn arith_mod_op(left: Value, right: Value) -> Result<Value, RuntimeError> {
    let (left, right) = (left.into_deref(), right.into_deref());
    // `mod` divides with `div`, and its error says so: `div` reads a NaN and an
    // infinity as 0.
    let no_divisor = |v: &Value| match v.view() {
        ValueView::Num(divisor) => divisor == 0.0 || !divisor.is_finite(),
        _ => (v.is_numeric() || is_duration(v)) && v.to_f64() == 0.0,
    };
    let refuse = |numerator: &Value| {
        Err(RuntimeError::numeric_divide_by_zero_full(
            Some(numerator.clone()),
            Some("div"),
        ))
    };
    if let Some(failure) = crate::runtime::utils::str_numeric_operand_failure(&right) {
        return Ok(failure);
    }
    // A `Duration` stays one, as under `%`; under anything else it is a `Num`.
    if let Some(seconds) = instance_duration_raw_value(&left) {
        let right = match instance_duration_raw_value(&right) {
            Some(raw) => real_to_rat(&raw),
            None => crate::runtime::coerce_to_numeric(right),
        };
        if no_divisor(&right) {
            return refuse(&seconds);
        }
        let rest = arith_mod_op(real_to_rat(&seconds), real_to_rat(&right))?;
        crate::runtime::Interpreter::unhandled_failure_error(&rest)?;
        return Ok(make_duration_from_value(super::temporal::tai_rat(&rest)));
    }
    let right = match instance_duration_raw_value(&right).or_else(|| instance_instant_raw(&right)) {
        Some(seconds) => Value::num(seconds.to_f64()),
        None => right,
    };
    // `$a - $b * ($a div $b)`: a number less than an `Instant` is one.
    if let Some(seconds) = instance_instant_raw(&left) {
        let right = crate::runtime::coerce_to_numeric(right);
        if no_divisor(&right) {
            return refuse(&left);
        }
        let rest = arith_mod_op(seconds, right)?;
        crate::runtime::Interpreter::unhandled_failure_error(&rest)?;
        return Ok(super::add_sub::make_instant(rest));
    }
    let left_failure = crate::runtime::utils::str_numeric_operand_failure(&left);
    let (l, r) = crate::runtime::coerce_numeric(left, right);
    // `$a - $b * ($a div $b)` uses up the Failure of `div` at once.
    if no_divisor(&r) {
        return refuse(&l);
    }
    if let Some(failure) = left_failure {
        return Ok(failure);
    }
    let is_int = |v: &Value| matches!(v.view(), ValueView::Int(_) | ValueView::BigInt(_));
    let is_real = |v: &Value| {
        is_int(v)
            || matches!(
                v.view(),
                ValueView::Rat(..)
                    | ValueView::FatRat(..)
                    | ValueView::BigRat(..)
                    | ValueView::Num(_)
            )
    };
    if !(is_int(&l) && is_int(&r)) && is_real(&l) && is_real(&r) {
        let quotient = super::int_div(&l, &r);
        if matches!(quotient.view(), ValueView::Int(_) | ValueView::BigInt(_)) {
            return Ok(super::arith_sub(l, arith_mul(quotient, r)));
        }
        crate::runtime::Interpreter::unhandled_failure_error(&quotient)?;
        return Ok(quotient);
    }
    arith_mod(l, r)
}

pub(crate) fn arith_mod(left: Value, right: Value) -> Result<Value, RuntimeError> {
    let (left, right) = (left.into_deref(), right.into_deref());
    if let Some(raw) = instance_duration_raw_value(&left)
        && (right.is_numeric() || is_duration(&right))
    {
        let right = instance_duration_raw_value(&right).unwrap_or(right);
        // Duration % Real => Duration. Compute with exact rational arithmetic
        // (the same code path as a plain modulo) so the result is eqv to
        // Duration.new($seconds % $real). A zero divisor's Failure is used up here.
        let modded = arith_mod(real_to_rat(&raw), right)?;
        crate::runtime::Interpreter::unhandled_failure_error(&modded)?;
        return Ok(make_duration_from_value(super::temporal::tai_rat(&modded)));
    }
    let (mut l, mut r) = crate::runtime::coerce_numeric(left, right);
    // `%` works on `Real`s: a `Complex` operand is its `.Real`.
    for operand in [&mut l, &mut r] {
        if let ValueView::Complex(re, im) = operand.view() {
            if im != 0.0 {
                return Ok(crate::runtime::complex_real::not_real_failure(
                    re, im, operand,
                ));
            }
            *operand = Value::num(re);
        }
    }
    // Mixed Num/Rat modulo should use floating semantics; routing through
    // exact-rational reduction loses expected precision behavior for cases like
    // 1.01 % 0.2 (should be ~0.01).
    if matches!(l.view(), ValueView::Num(_))
        && matches!(
            r.view(),
            ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _)
        )
    {
        r = Value::num(crate::runtime::to_float_value(&r).unwrap_or(f64::NAN));
    } else if matches!(r.view(), ValueView::Num(_))
        && matches!(
            l.view(),
            ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _)
        )
    {
        l = Value::num(crate::runtime::to_float_value(&l).unwrap_or(f64::NAN));
    }
    // Exact rational modulo (divisor-sign semantics) via big-rational parts so
    // that large operands such as `(7/1) % (2**66)` are handled exactly instead
    // of falling through to a 0 result.
    let l_is_rat = matches!(
        l.view(),
        ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _)
    );
    let r_is_rat = matches!(
        r.view(),
        ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _)
    );
    if (l_is_rat || r_is_rat)
        && let (Some((an, ad)), Some((bn, bd))) = (to_big_rat_parts(&l), to_big_rat_parts(&r))
    {
        if ad.is_zero() || bn.is_zero() && bd.is_zero() {
            return Err(RuntimeError::rational_method_divide_by_zero("floor"));
        }
        if bn.is_zero() {
            return Err(RuntimeError::numeric_divide_by_zero());
        }
        let num = num_integer::Integer::mod_floor(&(&an * &bd), &(&ad * &bn));
        let den = &ad * &bd;
        let has_fat_rat = is_fat_rat_like(&l) || is_fat_rat_like(&r);
        return Ok(if has_fat_rat {
            // FatRat % ... stays a FatRat; make_big_fat_rat preserves the flavour
            // whether the result reduces into i64 range or needs big integers.
            crate::value::make_big_fat_rat(num, den)
        } else {
            crate::value::make_big_rat_arith(num, den)
        });
    }
    {
        // Integer `%` by zero reports the dividend and `using %`, like Rakudo
        // (`Attempt to divide 7 by zero using %`). Like `div`, this is a soft
        // Failure (returned, not thrown) — it only dies when sunk or demanded.
        let mod_div0 = |dividend: &Value| {
            RuntimeError::divide_by_zero_failure(Some(dividend.clone()), Some("%"))
        };
        Ok(match (l.view(), r.view()) {
            (ValueView::Int(a), ValueView::Int(0)) => {
                return Ok(mod_div0(&Value::int(a)));
            }
            (ValueView::BigInt(a), ValueView::Int(0)) => {
                return Ok(mod_div0(&Value::from_bigint((**a).clone())));
            }
            (ValueView::Int(a), ValueView::BigInt(b)) if b.is_zero() => {
                return Ok(mod_div0(&Value::int(a)));
            }
            (ValueView::BigInt(a), ValueView::BigInt(b)) if b.is_zero() => {
                return Ok(mod_div0(&Value::from_bigint((**a).clone())));
            }
            (ValueView::Int(a), ValueView::Int(b)) => Value::int(super::int_mod_i64(a, b)),
            (ValueView::BigInt(a), ValueView::Int(b)) => {
                let bb = num_bigint::BigInt::from(b);
                Value::from_bigint(num_integer::Integer::mod_floor(a.as_ref(), &bb))
            }
            (ValueView::Int(a), ValueView::BigInt(b)) => {
                let aa = num_bigint::BigInt::from(a);
                Value::from_bigint(num_integer::Integer::mod_floor(&aa, b.as_ref()))
            }
            (ValueView::BigInt(a), ValueView::BigInt(b)) => {
                Value::from_bigint(num_integer::Integer::mod_floor(a.as_ref(), b.as_ref()))
            }
            (ValueView::Num(a), ValueView::Num(0.0)) => {
                return Ok(RuntimeError::divide_by_zero_failure(
                    Some(Value::num(a)),
                    Some("%"),
                ));
            }
            (ValueView::Num(a), ValueView::Num(b)) => Value::num(float_mod_floor(a, b)),
            (_, ValueView::Num(0.0)) => {
                return Ok(RuntimeError::divide_by_zero_failure(
                    Some(l.clone()),
                    Some("%"),
                ));
            }
            (ValueView::Int(a), ValueView::Num(b)) => Value::num(float_mod_floor(a as f64, b)),
            (ValueView::Num(a), ValueView::Int(0)) => {
                return Ok(RuntimeError::divide_by_zero_failure(
                    Some(Value::num(a)),
                    Some("%"),
                ));
            }
            (ValueView::Num(a), ValueView::Int(b)) => Value::num(float_mod_floor(a, b as f64)),
            (ValueView::BigInt(_), ValueView::Num(_))
            | (ValueView::Num(_), ValueView::BigInt(_)) => {
                Value::num(float_mod_floor(l.to_f64(), r.to_f64()))
            }
            _ => Value::int(0),
        })
    }
}
