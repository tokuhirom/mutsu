//! The one implementation of Raku's integer operators (ADR-0118): `div`,
//! `+&` / `+|` / `+^`, `+<` / `+>`, and the i64 edge cases of `prefix:<->`
//! and `.abs`.
//!
//! Each used to be written separately by the VM opcode, the reduction /
//! metaop fold and the methods, and they had drifted: `[div] 7, -2` used
//! Euclidean division while `7 div -2` floored, `5.5 +& 3` answered 0 while
//! `[+&] 5.5, 3` answered 1, `-$min` (i64::MIN) became a Num, and
//! `$min div -1` panicked the interpreter. Every layer now calls these.
//!
//! Raku integers are arbitrary precision, so an i64 result that overflows is
//! promoted to a BigInt here -- never wrapped (that is the native `int` /
//! `nqp::*_i` contract, which lives in `runtime::nqp_pure`).

use num_bigint::BigInt;
use num_traits::{FromPrimitive, ToPrimitive, Zero};

use crate::value::{RuntimeError, Value, ValueView};

/// An operand of an integer operator, coerced the way Rakudo's `Int()`
/// coercion does: Int/BigInt as they are, a Num or Rational truncated toward
/// zero (at full precision, not through i64), a Str numified first, anything
/// else through `runtime::to_int`.
pub(crate) fn int_operand(v: &Value) -> Value {
    match v.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => v.clone(),
        ValueView::Num(f) if f.is_finite() => {
            if f.abs() < 9.0e18 {
                Value::int(f as i64)
            } else {
                BigInt::from_f64(f.trunc()).map_or_else(|| Value::int(0), Value::from_bigint)
            }
        }
        ValueView::Rat(..) | ValueView::FatRat(..) | ValueView::BigRat(..) => {
            Value::from_bigint(v.to_bigint())
        }
        ValueView::Mixin(inner, _) => int_operand(inner),
        // A Scalar or element cell is transparent. Its content has to go
        // through this match -- `runtime::to_int` has no `Bool` arm, so a
        // hash element holding `True` came out as 0 (`%h<a> +| %h<a>` was 0).
        ValueView::Scalar(inner) => int_operand(inner),
        ValueView::ContainerRef(_) => int_operand(&v.deref_container()),
        // A Str (and anything else Cool) numifies first, the way `+$x` does,
        // so `"0x10" +& 3` sees 16.
        // A Set, Bag or Mix numifies to its total.
        ValueView::Str(_)
        | ValueView::Bool(_)
        | ValueView::Set(..)
        | ValueView::Bag(..)
        | ValueView::Mix(..) => {
            let n = crate::runtime::coerce_to_numeric(v.clone());
            if matches!(n.view(), ValueView::Str(_) | ValueView::Bool(_)) {
                Value::int(crate::runtime::to_int(&n))
            } else {
                int_operand(&n)
            }
        }
        _ => Value::int(crate::runtime::to_int(v)),
    }
}

/// The lazy X::Str::Numeric `Failure` an integer operator evaluates to when
/// either operand is a Str that cannot be numified (rakudo's `"a" +| 1` and
/// `"a" gcd 2` are Failures, not the `0`-coerced answer), or the
/// X::Numeric::CannotConvert one when it is `NaN` or infinite, or the
/// X::Numeric::DivideByZero one of `1/0`, which are no `Int`. The left operand is checked first; `None` otherwise.
///
/// Cost: O(n), n = length of a Str operand; O(1) otherwise.
fn integer_operand_failure(left: &Value, right: &Value) -> Option<Value> {
    use crate::runtime::utils::str_numeric_operand_failure;
    if left.as_int().is_some() && right.as_int().is_some() {
        return None;
    }
    str_numeric_operand_failure(left)
        .or_else(|| str_numeric_operand_failure(right))
        .or_else(|| no_int_operand_failure(left))
        .or_else(|| no_int_operand_failure(right))
}

/// The Failure of an operand that is no `Int`: `NaN`, an infinite one, or a
/// Rational over zero.
// Cost: O(n), n = length of a Str operand; O(1) otherwise.
fn no_int_operand_failure(operand: &Value) -> Option<Value> {
    let number = match operand.view() {
        ValueView::Num(number) => number,
        ValueView::Mixin(inner, _) => return no_int_operand_failure(inner),
        ValueView::Scalar(inner) => return no_int_operand_failure(inner),
        ValueView::ContainerRef(_) => return no_int_operand_failure(&operand.deref_container()),
        ValueView::Str(text) => {
            let read = crate::runtime::str_numeric::parse_raku_str_to_numeric(&text)?;
            if !matches!(read.view(), ValueView::Num(_)) {
                return no_int_operand_failure(&read);
            }
            read.to_f64()
        }
        ValueView::Rat(_, 0) | ValueView::FatRat(_, 0) => {
            return Some(RuntimeError::divide_by_zero_failure_for_method("Int"));
        }
        ValueView::BigRat(_, d) if d.is_zero() => {
            return Some(RuntimeError::divide_by_zero_failure_for_method("Int"));
        }
        _ => return None,
    };
    (!number.is_finite()).then(|| {
        crate::builtins::method_table::scalars::coerce::cannot_convert_to_int_failure(
            operand, number,
        )
    })
}

fn is_zero(v: &Value) -> bool {
    match v.view() {
        ValueView::Int(i) => i == 0,
        ValueView::BigInt(b) => b.is_zero(),
        _ => false,
    }
}

/// `$a div $b`: floored integer division of the two operands' `Int`
/// coercions. Division by zero is a soft `Failure`, as in Rakudo; the one
/// i64 case that overflows (`i64::MIN div -1`) is promoted to a BigInt.
///
/// Cost: O(1) for i64 operands; O(n^2) in the operand digits for BigInts.
pub(crate) fn int_div(left: &Value, right: &Value) -> Value {
    let (l, r) = (int_operand(left), int_operand(right));
    // Rakudo names the operand itself, not its `Int`.
    if is_zero(&r) {
        return RuntimeError::divide_by_zero_failure(Some(left.clone()), Some("div"));
    }
    if let Some(failure) = integer_operand_failure(left, right) {
        return failure;
    }
    if let (ValueView::Int(a), ValueView::Int(b)) = (l.view(), r.view()) {
        if let Some(q) = a.checked_div(b) {
            // `checked_div` truncates; step down when the signs differ and
            // the division was inexact, which is what flooring means.
            let q = if (a % b != 0) && ((a < 0) != (b < 0)) {
                q - 1
            } else {
                q
            };
            return Value::int(q);
        }
        // i64::MIN div -1: the only overflowing case.
        return Value::from_bigint(-BigInt::from(a));
    }
    Value::from_bigint(num_integer::Integer::div_floor(
        &l.to_bigint(),
        &r.to_bigint(),
    ))
}

/// Floored integer modulus of two i64s (`$a % $b` / `$a mod $b`), with the
/// divisor-sign result Raku gives. `b` must be non-zero. `i64::MIN % -1` is 0
/// rather than the overflow `i64::rem` panics on.
pub(crate) fn int_mod_i64(a: i64, b: i64) -> i64 {
    if b == -1 {
        return 0;
    }
    num_integer::Integer::mod_floor(&a, &b)
}

/// The three bitwise operators.
#[derive(Debug, Clone, Copy)]
pub(crate) enum BitOp {
    And,
    Or,
    Xor,
}

/// `$a ?& $b`, `$a ?| $b`, `$a ?^ $b`: the operator over the operands'
/// truthiness, as a `Bool`. The one implementation the opcodes and the
/// reduction fold share.
// Cost: O(1).
pub(crate) fn bool_bitop(left: &Value, right: &Value, op: BitOp) -> Value {
    let (l, r) = (left.truthy(), right.truthy());
    Value::truth(match op {
        BitOp::And => l & r,
        BitOp::Or => l | r,
        BitOp::Xor => l ^ r,
    })
}

/// `$a +& $b`, `$a +| $b`, `$a +^ $b` on the operands' `Int` coercions; a
/// non-numeric Str operand makes it an X::Str::Numeric `Failure`.
///
/// Cost: O(1) for i64 operands; O(n) in the operand digits for BigInts (or
/// the characters of a Str operand).
pub(crate) fn int_bitop(left: &Value, right: &Value, op: BitOp) -> Value {
    // Two plain small `Int`s: no Str operand to fail, no coercion.
    if let (Some(a), Some(b)) = (left.as_int(), right.as_int()) {
        return Value::int(match op {
            BitOp::And => a & b,
            BitOp::Or => a | b,
            BitOp::Xor => a ^ b,
        });
    }
    if let Some(failure) = integer_operand_failure(left, right) {
        return failure;
    }
    let (l, r) = (int_operand(left), int_operand(right));
    if let (ValueView::Int(a), ValueView::Int(b)) = (l.view(), r.view()) {
        return Value::int(match op {
            BitOp::And => a & b,
            BitOp::Or => a | b,
            BitOp::Xor => a ^ b,
        });
    }
    let (a, b) = (l.to_bigint(), r.to_bigint());
    Value::from_bigint(match op {
        BitOp::And => a & b,
        BitOp::Or => a | b,
        BitOp::Xor => a ^ b,
    })
}

/// A shift count as an i64. A wider one is refused, as by rakudo.
// Cost: O(1), O(n) for a Str of n characters.
fn shift_count(v: &Value) -> Result<i64, RuntimeError> {
    match int_operand(v).view() {
        ValueView::Int(i) => Ok(i),
        ValueView::BigInt(b) => Err(RuntimeError::new(format!(
            "Cannot unbox {} bit wide bigint into native integer. \
             Did you mix int and Int or literals?",
            b.bits()
        ))),
        _ => Ok(0),
    }
}

/// `$a +< $b` (a negative count shifts right); a non-numeric Str operand
/// makes it an X::Str::Numeric `Failure`.
///
/// Cost: O(n + b) in the operand's digits (or a Str operand's characters)
/// and the shift count.
pub(crate) fn int_shift_left(left: &Value, right: &Value) -> Result<Value, RuntimeError> {
    if let Some(failure) = integer_operand_failure(left, right) {
        return Ok(failure);
    }
    shift(int_operand(left), shift_count(right)?)
}

/// `$a +> $b` (a negative count shifts left). Right shifts are arithmetic:
/// a negative operand rounds toward negative infinity. A non-numeric Str
/// operand makes it an X::Str::Numeric `Failure`.
///
/// Cost: O(n + b) in the operand's digits (or a Str operand's characters)
/// and the shift count.
pub(crate) fn int_shift_right(left: &Value, right: &Value) -> Result<Value, RuntimeError> {
    if let Some(failure) = integer_operand_failure(left, right) {
        return Ok(failure);
    }
    shift(int_operand(left), shift_count(right)?.saturating_neg())
}

/// Shift `v` left by `count` bits (right when negative). A left shift by 2**31
/// bits or more is refused, with the text of rakudo's big integers.
// Cost: O(n + b), n = digits of `v`, b = `count` when it is positive.
fn shift(v: Value, count: i64) -> Result<Value, RuntimeError> {
    if count >= 0 {
        if let ValueView::Int(a) = v.view()
            && count < 63
            && let Some(r) = a.checked_mul(1i64 << count)
        {
            return Ok(Value::int(r));
        }
        if v.as_int() == Some(0) {
            return Ok(v);
        }
        if count > i64::from(i32::MAX) {
            return Err(RuntimeError::new("Error in mp_mul_2d: Value out of range"));
        }
        return Ok(Value::from_bigint(v.to_bigint() << (count as usize)));
    }
    let by = count.unsigned_abs();
    if let ValueView::Int(a) = v.view() {
        return Ok(Value::int(if by >= 64 {
            if a < 0 { -1 } else { 0 }
        } else {
            a >> by
        }));
    }
    Ok(Value::from_bigint(v.to_bigint() >> (by as usize)))
}

/// `-$i` for an i64: `-i64::MIN` is a BigInt, not a Num.
pub(crate) fn int_negate(i: i64) -> Value {
    i.checked_neg()
        .map_or_else(|| Value::from_bigint(-BigInt::from(i)), Value::int)
}

/// `$i.abs` for an i64: `i64::MIN.abs` is a BigInt, not a wrapped negative.
pub(crate) fn int_abs(i: i64) -> Value {
    i.checked_abs()
        .map_or_else(|| Value::from_bigint(-BigInt::from(i)), Value::int)
}

/// `+^ $a` (prefix bitwise negation) on the operand's `Int` coercion; `NaN`
/// and an infinity make it a `Failure`.
///
/// Cost: O(1) for an i64 operand; O(n) in the operand digits for a BigInt.
pub(crate) fn int_bitneg(v: &Value) -> Value {
    if let Some(failure) = no_int_operand_failure(v) {
        return failure;
    }
    let v = int_operand(v);
    match v.view() {
        ValueView::Int(i) => Value::int(!i),
        _ => Value::from_bigint(!v.to_bigint()),
    }
}

/// `$a.abs` on the operand's `Int` coercion, for any magnitude.
///
/// Cost: O(1) for an i64 operand; O(n) in the operand digits for a BigInt.
pub(crate) fn int_abs_value(v: &Value) -> Value {
    let v = int_operand(v);
    match v.view() {
        ValueView::Int(i) => int_abs(i),
        _ => Value::from_bigint(num_traits::Signed::abs(&v.to_bigint())),
    }
}

/// `$a gcd $b`: the non-negative greatest common divisor of the operands'
/// `Int` coercions (`0 gcd 0` is 0); a non-numeric Str operand makes it an
/// X::Str::Numeric `Failure`.
///
/// Cost: O(b) for operands fitting u128, b = operand bits; O(n^2) for
/// larger operands, n = operand words (Lehmer, `value::big_gcd`).
pub(crate) fn int_gcd(left: &Value, right: &Value) -> Value {
    if let Some(failure) = integer_operand_failure(left, right) {
        return failure;
    }
    if let (Some(a), Some(b)) = (integer_magnitude_u128(left), integer_magnitude_u128(right)) {
        let gcd = gcd_u128(a, b);
        return match i64::try_from(gcd) {
            Ok(small) => Value::int(small),
            Err(_) => Value::from_bigint(BigInt::from(gcd)),
        };
    }
    let a = int_operand(left).to_bigint();
    let b = int_operand(right).to_bigint();
    Value::from_bigint(crate::value::big_gcd::big_gcd(&a, &b))
}

fn integer_magnitude_u128(value: &Value) -> Option<u128> {
    match value.view() {
        ValueView::Int(i) => Some(u128::from(i.unsigned_abs())),
        ValueView::BigInt(n) => n.magnitude().to_u128(),
        _ => None,
    }
}

fn gcd_u128(mut a: u128, mut b: u128) -> u128 {
    if a == 0 {
        return b;
    }
    if b == 0 {
        return a;
    }
    let common_shift = (a | b).trailing_zeros();
    a >>= a.trailing_zeros();
    loop {
        b >>= b.trailing_zeros();
        if a > b {
            std::mem::swap(&mut a, &mut b);
        }
        b -= a;
        if b == 0 {
            return a << common_shift;
        }
    }
}

/// `$a lcm $b`: the non-negative least common multiple of the operands'
/// `Int` coercions; 0 when either operand is 0. A non-numeric Str operand
/// makes it an X::Str::Numeric `Failure`.
///
/// Cost: O(b) for operands fitting u128 whose product does too, b = operand
/// bits; O(n^2) in the operand digits otherwise.
pub(crate) fn int_lcm(left: &Value, right: &Value) -> Value {
    if let Some(failure) = integer_operand_failure(left, right) {
        return failure;
    }
    // Machine-width operands take the binary gcd `int_gcd` uses, with no
    // BigInt allocated (Math::Sequences' `[lcm]` over partitions, #19680).
    if let (Some(a), Some(b)) = (integer_magnitude_u128(left), integer_magnitude_u128(right)) {
        if a == 0 || b == 0 {
            return Value::int(0);
        }
        if let Some(lcm) = (a / gcd_u128(a, b)).checked_mul(b) {
            return match i64::try_from(lcm) {
                Ok(small) => Value::int(small),
                Err(_) => Value::from_bigint(BigInt::from(lcm)),
            };
        }
    }
    let a = num_traits::Signed::abs(&int_operand(left).to_bigint());
    let b = num_traits::Signed::abs(&int_operand(right).to_bigint());
    if a.is_zero() || b.is_zero() {
        return Value::int(0);
    }
    let g = num_integer::Integer::gcd(&a, &b);
    Value::from_bigint(&a / &g * &b)
}

/// Three-way comparison of the operands' `Int` coercions, at full precision.
///
/// Cost: O(1) for i64 operands; O(n) in the operand digits for BigInts.
pub(crate) fn int_cmp(left: &Value, right: &Value) -> std::cmp::Ordering {
    let (l, r) = (int_operand(left), int_operand(right));
    if let (ValueView::Int(a), ValueView::Int(b)) = (l.view(), r.view()) {
        return a.cmp(&b);
    }
    l.to_bigint().cmp(&r.to_bigint())
}

/// The digits `Int.base` and `nqp::base_I` render with: `0-9A-Z` for the
/// radixes Raku allows, continuing `a-z+/` up to 64 as MoarVM's libtommath
/// does for `nqp::base_I`.
const BASE_DIGITS: &[u8; 64] = b"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz+/";

/// The one rendering of an integer in radix `radix` (2..=64), shared by
/// `Int.base` and `nqp::base_I`: upper-case digits, a leading `-` for a
/// negative value, `"0"` for zero. The caller validates the radix.
// Cost: O(d^2), d = digits of the operand (one bignum division per digit).
pub(crate) fn int_to_base(v: &Value, radix: u32) -> String {
    debug_assert!((2..=64).contains(&radix));
    let n = int_operand(v).to_bigint();
    let negative = num_traits::Signed::is_negative(&n);
    let mut mag = num_traits::Signed::abs(&n);
    if mag.is_zero() {
        return "0".to_string();
    }
    let radix_big = BigInt::from(radix);
    let mut buf = Vec::new();
    while !mag.is_zero() {
        let digit = num_traits::ToPrimitive::to_usize(&(&mag % &radix_big)).unwrap_or(0);
        buf.push(BASE_DIGITS[digit]);
        mag /= &radix_big;
    }
    if negative {
        buf.push(b'-');
    }
    buf.reverse();
    String::from_utf8(buf).expect("base digits are ASCII")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn s(v: Value) -> String {
        v.to_string_value()
    }

    #[test]
    fn div_floors_and_promotes() {
        assert_eq!(s(int_div(&Value::int(7), &Value::int(-2))), "-4");
        assert_eq!(s(int_div(&Value::int(-7), &Value::int(2))), "-4");
        assert_eq!(s(int_div(&Value::int(7), &Value::int(2))), "3");
        assert_eq!(
            s(int_div(&Value::int(i64::MIN), &Value::int(-1))),
            "9223372036854775808"
        );
        assert_eq!(s(int_div(&Value::num(7.5), &Value::int(2))), "3");
    }

    #[test]
    fn mod_min_by_minus_one_is_zero() {
        assert_eq!(int_mod_i64(i64::MIN, -1), 0);
        assert_eq!(int_mod_i64(-7, 3), 2);
        assert_eq!(int_mod_i64(7, -3), -2);
    }

    #[test]
    fn bitops_truncate_non_integers() {
        assert_eq!(
            s(int_bitop(&Value::num(5.5), &Value::int(3), BitOp::And)),
            "1"
        );
        assert_eq!(
            s(int_bitop(&Value::num(5.5), &Value::int(2), BitOp::Or)),
            "7"
        );
    }

    #[test]
    fn shifts_promote_and_round_down() {
        assert_eq!(
            s(int_shift_left(&Value::int(1), &Value::int(64)).expect("a small count")),
            "18446744073709551616"
        );
        assert_eq!(
            s(int_shift_right(&Value::int(-8), &Value::int(1)).expect("a small count")),
            "-4"
        );
        assert_eq!(
            s(int_shift_right(&Value::int(-1), &Value::int(100)).expect("a small count")),
            "-1"
        );
        assert_eq!(
            s(int_shift_left(&Value::int(8), &Value::int(-2)).expect("a small count")),
            "2"
        );
    }

    #[test]
    fn base_renders_upper_case_with_sign() {
        assert_eq!(int_to_base(&Value::int(255), 16), "FF");
        assert_eq!(int_to_base(&Value::int(-255), 2), "-11111111");
        assert_eq!(int_to_base(&Value::int(0), 10), "0");
        assert_eq!(int_to_base(&Value::int(i64::MIN), 16), "-8000000000000000");
        assert_eq!(int_to_base(&Value::int(10), 37), "A");
    }

    #[test]
    fn min_negate_and_abs_are_bigints() {
        assert_eq!(s(int_negate(i64::MIN)), "9223372036854775808");
        assert_eq!(s(int_abs(i64::MIN)), "9223372036854775808");
    }
}
