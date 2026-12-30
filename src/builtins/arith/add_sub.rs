//! Addition and subtraction arithmetic operators.

use super::is_complex;
use super::range::range_arith;
use super::rat::{
    big_int_add, big_int_sub, is_fat_rat_like, make_fat_rat, needs_bigrat_path, rat_add_checked,
    rat_sub_checked, to_big_rat_parts,
};
use super::temporal::{
    instance_datetime_parts, instance_days, instance_duration_raw_value, instance_instant_raw,
    instance_instant_value, make_duration_from_value, make_duration_real, numify_beside_temporal,
    rebuild_date_like, shift_datetime, value_add, value_sub,
};
use crate::value::temporal_second::{datetime_to_tai_nanos, nanos_of, seconds_of_nanos};
use crate::value::{RuntimeError, Value, ValueView, make_big_fat_rat};
use num_bigint::BigInt as NumBigInt;

/// An Instant holding `tai` seconds, stored as Rakudo stores them (see
/// [`super::temporal::tai_rat`]).
// Cost: O(d), see `tai_rat`.
pub(crate) fn make_instant(tai: Value) -> Value {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("value".to_string(), super::temporal::tai_rat(&tai));
    Value::make_instance(crate::sym!("Instant"), attrs)
}

// ── Arithmetic operators ─────────────────────────────────────────────
pub(crate) fn arith_add(left: Value, right: Value) -> Result<Value, RuntimeError> {
    // Phase 2 element container: a `:=`-bound element cell may reach an arith op
    // directly (e.g. `@a.reduce(&[+])` folds raw items); read through the cell.
    let (left, right) = (left.into_deref(), right.into_deref());
    // Fast path: a pair of plain integers with at least one big operand. None
    // of the Whatever/Range/Date/Instant/Duration guards below can match a bare
    // Int/BigInt, and for a wide operand walking them costs more than the
    // arithmetic itself. The machine-word pair is answered first: the VM
    // opcode fast-paths it too, but a reduction fold and a `callsame` into the
    // core candidate arrive here with it (#10111). An overflowing pair still
    // needs the widening below.
    if let (Some(a), Some(b)) = (left.as_int(), right.as_int())
        && let Some(sum) = a.checked_add(b)
    {
        return Ok(Value::int(sum));
    }
    if let Some(sum) = big_int_add(&left, &right) {
        return Ok(sum);
    }
    // An element that is not there (`sub f { %h<a c> }; [+] f()`) counts as
    // what a read of it answers.
    if left.is_hash_entry_ref_value() || right.is_hash_entry_ref_value() {
        return arith_add(left.hash_entry_read(), right.hash_entry_read());
    }
    // A bare Whatever value reaching `+` is NOT a curry point (those are wrapped
    // into a WhateverCode at parse time), and a bare Sub/Block has no `.Numeric`
    // candidate either. Numifying either dies in Raku, e.g. `&infix:<+>(*, 42)`
    // invokes `+` with a Whatever argument (#9791). Checked here (not just in
    // the VM opcode's coercion bridge) because a reduction fold
    // (`[+] $b, $c`, `$b Z+ $c`) calls this directly with 2+ elements.
    crate::runtime::require_numeric_candidate(&left)?;
    crate::runtime::require_numeric_candidate(&right)?;
    let (left, right) = numify_beside_temporal(left, right);
    // Range + Real (commutative): shift both bounds, preserving exclusivity.
    let add_endpoint = |a: Value, b: Value| arith_add(a, b).unwrap_or(Value::int(0));
    if let Some(range) = range_arith(&left, &right, &add_endpoint)
        .or_else(|| range_arith(&right, &left, &add_endpoint))
    {
        return Ok(range);
    }
    // Date + Int: add days
    if let Some(days) = instance_days(&left)
        && let ValueView::Int(delta) = right.view()
    {
        return Ok(rebuild_date_like(&left, days + delta));
    }
    if let Some(days) = instance_days(&right)
        && let ValueView::Int(delta) = left.view()
    {
        return Ok(rebuild_date_like(&right, days + delta));
    }
    // Instant + Instant is illegal
    let is_moment =
        |v: &Value| instance_instant_value(v).is_some() || instance_datetime_parts(v).is_some();
    if is_moment(&left) && is_moment(&right) {
        return Err(RuntimeError::new(
            "Adding two Instant values has no meaning.\nDid you mean to subtract?  Perhaps you need to convert to .Numeric first?",
        ));
    }
    // Instant + Duration => Instant, exact when both hold Rats.
    if let Some(tai) = instance_instant_raw(&left)
        && let Some(dur) = instance_duration_raw_value(&right)
    {
        return Ok(make_instant(value_add(tai, dur)));
    }
    if let Some(tai) = instance_instant_raw(&right)
        && let Some(dur) = instance_duration_raw_value(&left)
    {
        return Ok(make_instant(value_add(dur, tai)));
    }
    // Instant + Numeric => Instant (add to TAI value)
    if let Some(tai) = instance_instant_raw(&left)
        && right.is_numeric()
    {
        return Ok(make_instant(value_add(tai, right)));
    }
    if let Some(tai) = instance_instant_raw(&right)
        && left.is_numeric()
    {
        return Ok(make_instant(value_add(left, tai)));
    }
    // Duration + Duration => Duration
    if let (Some(a), Some(b)) = (
        instance_duration_raw_value(&left),
        instance_duration_raw_value(&right),
    ) {
        return Ok(make_duration_real(&value_add(a, b)));
    }
    // Duration + Numeric => Duration
    if let Some(dur) = instance_duration_raw_value(&left)
        && right.is_numeric()
    {
        return Ok(make_duration_real(&value_add(dur, right)));
    }
    if let Some(dur) = instance_duration_raw_value(&right)
        && left.is_numeric()
    {
        return Ok(make_duration_real(&value_add(left, dur)));
    }
    // DateTime + Duration => DateTime
    if let Some(parts) = instance_datetime_parts(&left)
        && let Some(delta) = instance_duration_raw_value(&right)
    {
        return Ok(shift_datetime(&left, &parts, nanos_of(&delta)));
    }
    if let Some(delta) = instance_duration_raw_value(&left)
        && let Some(parts) = instance_datetime_parts(&right)
    {
        return Ok(shift_datetime(&right, &parts, nanos_of(&delta)));
    }
    let (l, r) = crate::runtime::coerce_numeric(left, right);
    Ok(arith_add_coerced(l, r))
}

fn arith_add_coerced(l: Value, r: Value) -> Value {
    if matches!(l.view(), ValueView::Complex(_, _)) || matches!(r.view(), ValueView::Complex(_, _))
    {
        let (ar, ai) = crate::runtime::to_complex_parts(&l).unwrap_or((0.0, 0.0));
        let (br, bi) = crate::runtime::to_complex_parts(&r).unwrap_or((0.0, 0.0));
        // A `Real` operand leaves the imaginary part alone (`1 + <0-0i>`).
        let im = match (is_complex(&l), is_complex(&r)) {
            (true, false) => ai,
            (false, true) => bi,
            _ => ai + bi,
        };
        Value::complex(ar + br, im)
    } else if let Some(sum) = big_int_add(&l, &r) {
        sum
    } else if let (Some((an, ad)), Some((bn, bd))) = (to_big_rat_parts(&l), to_big_rat_parts(&r))
        && needs_bigrat_path(&l, &r)
    {
        let has_fat_rat = is_fat_rat_like(&l) || is_fat_rat_like(&r);
        let result =
            super::rat::big_rat_op_value(super::rat::RatOp::Add, (an, ad), (bn, bd), has_fat_rat);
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
                if let (Some(n), Some(d)) = (
                    an.checked_mul(bd).and_then(|left| {
                        bn.checked_mul(ad).and_then(|right| left.checked_add(right))
                    }),
                    ad.checked_mul(bd),
                ) {
                    make_fat_rat(n, d)
                } else {
                    let n = NumBigInt::from(an) * NumBigInt::from(bd)
                        + NumBigInt::from(bn) * NumBigInt::from(ad);
                    let d = NumBigInt::from(ad) * NumBigInt::from(bd);
                    let result = make_big_fat_rat(n, d);
                    if let ValueView::Rat(n, d) = result.view() {
                        Value::fat_rat_raw(n, d)
                    } else {
                        result
                    }
                }
            } else {
                rat_add_checked(an, ad, bn, bd)
            }
        } else {
            match (l.view(), r.view()) {
                (ValueView::Int(a), ValueView::Int(b)) => match a.checked_add(b) {
                    Some(sum) => Value::int(sum),
                    None => Value::from_bigint(
                        num_bigint::BigInt::from(a) + num_bigint::BigInt::from(b),
                    ),
                },
                (ValueView::Num(a), ValueView::Num(b)) => Value::num(a + b),
                (ValueView::Int(a), ValueView::Num(b)) => Value::num(a as f64 + b),
                (ValueView::Num(a), ValueView::Int(b)) => Value::num(a + b as f64),
                _ => Value::int(0),
            }
        }
    } else {
        let lf = crate::runtime::to_float_value(&l);
        let rf = crate::runtime::to_float_value(&r);
        if let (Some(a), Some(b)) = (lf, rf) {
            Value::num(a + b)
        } else {
            match (l.view(), r.view()) {
                (ValueView::Int(a), ValueView::Int(b)) => match a.checked_add(b) {
                    Some(sum) => Value::int(sum),
                    None => Value::from_bigint(
                        num_bigint::BigInt::from(a) + num_bigint::BigInt::from(b),
                    ),
                },
                (ValueView::Num(a), ValueView::Num(b)) => Value::num(a + b),
                (ValueView::Int(a), ValueView::Num(b)) => Value::num(a as f64 + b),
                (ValueView::Num(a), ValueView::Int(b)) => Value::num(a + b as f64),
                _ => Value::int(0),
            }
        }
    }
}

pub(crate) fn arith_sub(left: Value, right: Value) -> Value {
    let (left, right) = (left.into_deref(), right.into_deref());
    // Fast path: a pair of plain integers with at least one big operand -- see
    // the note in `arith_add`; no Range/Date/Instant/Duration guard below can
    // match a bare Int/BigInt either. A machine-word pair first, as in
    // `arith_add`.
    if let (Some(a), Some(b)) = (left.as_int(), right.as_int())
        && let Some(diff) = a.checked_sub(b)
    {
        return Value::int(diff);
    }
    if let Some(diff) = big_int_sub(&left, &right) {
        return diff;
    }
    // As in `arith_add`: an element that is not there is read.
    if left.is_hash_entry_ref_value() || right.is_hash_entry_ref_value() {
        return arith_sub(left.hash_entry_read(), right.hash_entry_read());
    }
    let (left, right) = numify_beside_temporal(left, right);
    if let (Some(a), Some(b)) = (instance_instant_raw(&left), instance_instant_raw(&right)) {
        return make_duration_real(&value_sub(a, b));
    }
    if let Some(a) = instance_instant_raw(&left)
        && let Some(dur) = instance_duration_raw_value(&right)
    {
        return make_instant(value_sub(a, dur));
    }
    if let Some(a) = instance_instant_raw(&left)
        && right.is_numeric()
    {
        return make_instant(value_sub(a, right));
    }
    // Duration - Duration returns Duration
    if let (Some(a), Some(b)) = (
        instance_duration_raw_value(&left),
        instance_duration_raw_value(&right),
    ) {
        return make_duration_real(&value_sub(a, b));
    }
    // Duration - Numeric returns Duration
    if let Some(a) = instance_duration_raw_value(&left)
        && right.is_numeric()
    {
        return make_duration_real(&value_sub(a, right));
    }
    // `Real - Duration` has no candidate of its own: both are `Num`s.
    if let Some(b) = instance_duration_raw_value(&right)
        && left.is_numeric()
        && !matches!(left.view(), ValueView::Complex(..))
    {
        return Value::num(left.to_f64() - b.to_f64());
    }
    // DateTime - DateTime => Duration
    if let (Some(l), Some(r)) = (
        instance_datetime_parts(&left),
        instance_datetime_parts(&right),
    ) {
        let nanos = datetime_to_tai_nanos(&l) - datetime_to_tai_nanos(&r);
        return make_duration_real(&seconds_of_nanos(nanos));
    }
    // DateTime - Duration => DateTime
    if let Some(parts) = instance_datetime_parts(&left)
        && let Some(delta) = instance_duration_raw_value(&right)
    {
        return shift_datetime(&left, &parts, -nanos_of(&delta));
    }
    if let (Some(a), Some(b)) = (instance_days(&left), instance_days(&right)) {
        return Value::int(a - b);
    }
    if let Some(days) = instance_days(&left)
        && let ValueView::Int(delta) = right.view()
    {
        return rebuild_date_like(&left, days - delta);
    }
    // `Duration - Instant` is a Duration, and any other number beside an
    // Instant is subtracted from in Num.
    let right_tai = instance_instant_raw(&right).or_else(|| {
        let parts = instance_datetime_parts(&right)?;
        Some(seconds_of_nanos(datetime_to_tai_nanos(&parts)))
    });
    if let Some(tai) = right_tai {
        if let Some(seconds) = instance_duration_raw_value(&left) {
            return make_duration_from_value(value_sub(seconds, tai));
        }
        if left.is_numeric() && !matches!(left.view(), ValueView::Complex(_, _)) {
            return Value::num(left.to_f64() - tai.to_f64());
        }
    }
    // Range - Real: shift both bounds (only when the Range is on the left;
    // `Real - Range` numifies the Range, matching Raku).
    if let Some(range) = range_arith(&left, &right, &arith_sub) {
        return range;
    }
    let (l, r) = crate::runtime::coerce_numeric(left, right);
    if matches!(l.view(), ValueView::Complex(_, _)) || matches!(r.view(), ValueView::Complex(_, _))
    {
        let (ar, ai) = crate::runtime::to_complex_parts(&l).unwrap_or((0.0, 0.0));
        let (br, bi) = crate::runtime::to_complex_parts(&r).unwrap_or((0.0, 0.0));
        // `1 - <0+0i>` is `<1-0i>`: a `Real` minuend negates the imaginary part.
        let im = match (is_complex(&l), is_complex(&r)) {
            (true, false) => ai,
            (false, true) => -bi,
            _ => ai - bi,
        };
        Value::complex(ar - br, im)
    } else if let Some(diff) = big_int_sub(&l, &r) {
        diff
    } else if let (Some((an, ad)), Some((bn, bd))) = (to_big_rat_parts(&l), to_big_rat_parts(&r))
        && needs_bigrat_path(&l, &r)
    {
        let has_fat_rat = is_fat_rat_like(&l) || is_fat_rat_like(&r);
        let result =
            super::rat::big_rat_op_value(super::rat::RatOp::Sub, (an, ad), (bn, bd), has_fat_rat);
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
                if let (Some(n), Some(d)) = (
                    an.checked_mul(bd).and_then(|left| {
                        bn.checked_mul(ad).and_then(|right| left.checked_sub(right))
                    }),
                    ad.checked_mul(bd),
                ) {
                    make_fat_rat(n, d)
                } else {
                    let n = NumBigInt::from(an) * NumBigInt::from(bd)
                        - NumBigInt::from(bn) * NumBigInt::from(ad);
                    let d = NumBigInt::from(ad) * NumBigInt::from(bd);
                    let result = make_big_fat_rat(n, d);
                    if let ValueView::Rat(n, d) = result.view() {
                        Value::fat_rat_raw(n, d)
                    } else {
                        result
                    }
                }
            } else {
                rat_sub_checked(an, ad, bn, bd)
            }
        } else {
            match (l.view(), r.view()) {
                (ValueView::Int(a), ValueView::Int(b)) => match a.checked_sub(b) {
                    Some(diff) => Value::int(diff),
                    None => Value::from_bigint(
                        num_bigint::BigInt::from(a) - num_bigint::BigInt::from(b),
                    ),
                },
                (ValueView::Num(a), ValueView::Num(b)) => Value::num(a - b),
                (ValueView::Int(a), ValueView::Num(b)) => Value::num(a as f64 - b),
                (ValueView::Num(a), ValueView::Int(b)) => Value::num(a - b as f64),
                _ => Value::int(0),
            }
        }
    } else if let Some(diff) = big_int_sub(&l, &r) {
        diff
    } else {
        let lf = crate::runtime::to_float_value(&l);
        let rf = crate::runtime::to_float_value(&r);
        if let (Some(a), Some(b)) = (lf, rf) {
            Value::num(a - b)
        } else {
            match (l.view(), r.view()) {
                (ValueView::Int(a), ValueView::Int(b)) => match a.checked_sub(b) {
                    Some(diff) => Value::int(diff),
                    None => Value::from_bigint(
                        num_bigint::BigInt::from(a) - num_bigint::BigInt::from(b),
                    ),
                },
                (ValueView::Num(a), ValueView::Num(b)) => Value::num(a - b),
                (ValueView::Int(a), ValueView::Num(b)) => Value::num(a as f64 - b),
                (ValueView::Num(a), ValueView::Int(b)) => Value::num(a - b as f64),
                _ => Value::int(0),
            }
        }
    }
}
