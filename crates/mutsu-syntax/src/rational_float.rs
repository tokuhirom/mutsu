//! The float nearest to a ratio of two integers.

use num_bigint::BigInt as NumBigInt;
use num_traits::{Signed, ToPrimitive, Zero};

/// `n / d` as the nearest f64, for a native-int `Rat`/`FatRat` (`d != 0`).
///
/// When both parts are exactly representable (|x| <= 2^53) one IEEE division
/// is already correctly rounded. Past that, converting each part first
/// rounds it on its own: `-9992370000000001 / 250000000000000` (the literal
/// `-39.969480000000004`) came out as `-39.96948`, so the exact ratio goes
/// through [`bigrat_to_f64`] instead.
// Cost: O(1).
pub fn rat_to_f64(n: i64, d: i64) -> f64 {
    const EXACT: u64 = 1 << 53;
    if n.unsigned_abs() <= EXACT && d.unsigned_abs() <= EXACT {
        n as f64 / d as f64
    } else {
        bigrat_to_f64(&NumBigInt::from(n), &NumBigInt::from(d))
    }
}

/// Convert a BigInt ratio n/d to f64 with correct rounding.
/// Uses bit-level scaling to avoid precision loss from independent to_f64() conversions.
pub fn bigrat_to_f64(n: &NumBigInt, d: &NumBigInt) -> f64 {
    if d.is_zero() {
        return if n.is_zero() {
            f64::NAN
        } else if n.is_negative() {
            f64::NEG_INFINITY
        } else {
            f64::INFINITY
        };
    }
    let sign = n.is_negative() != d.is_negative();
    let na = n.abs();
    let da = d.abs();
    if na.is_zero() {
        return if sign { -0.0 } else { 0.0 };
    }
    // Compute bit counts to estimate the magnitude of the result.
    // Then shift so the quotient has ~55 significant bits (enough for f64 + rounding).
    let n_bits = na.bits();
    let d_bits = da.bits();
    let target_bits: u64 = 55;
    // We want quotient = (na << shift) / da to have ~target_bits significant bits.
    // quotient_bits ~ n_bits + shift - d_bits, so shift = target_bits - n_bits + d_bits.
    let shift = if d_bits + target_bits > n_bits {
        (d_bits + target_bits - n_bits) as u32
    } else {
        0u32
    };
    let scaled = &na << shift;
    let mut quotient = &scaled / &da;
    // The quotient was truncated: when the division left a remainder, mark the
    // lost bits with a sticky low bit, so the conversion below rounds the
    // exact ratio and not a value that sits exactly on a rounding midpoint
    // (`29849362802126903/6250000000000000` came out one ulp low). The quotient
    // has at least 55 bits, so the sticky bit is below the 53-bit result and
    // the guard bit.
    if !(&scaled % &da).is_zero() {
        quotient |= NumBigInt::from(1u8);
    }
    let qf = quotient.to_f64().unwrap_or(f64::INFINITY);
    // Scale back: divide by 2^shift. `2.0f64.powi(-shift)` computed as a
    // single value underflows to exactly 0.0 once `shift` exceeds ~1074 (the
    // smallest subnormal double's exponent) -- even though the correctly
    // rounded PRODUCT `qf * 2^-shift` can still be a nonzero (possibly
    // subnormal) double, since `qf` itself carries roughly `target_bits`
    // bits of magnitude back the other way (e.g. `1 / 2**1023`: qf ~ 2^55,
    // shift = 1078, and the true result 2^-1023 is a representable
    // subnormal, but `2.0f64.powi(-1078)` alone is already 0.0). Split into
    // chunks no single one of which can underflow on its own; each
    // intermediate `f64` multiply is correctly rounded by IEEE 754, so
    // gradual underflow into (or below) the subnormal range happens on the
    // final chunk exactly as it would for one un-split multiply that didn't
    // itself underflow.
    let result = scale_by_neg_pow2(qf, shift);
    if sign { -result } else { result }
}

/// `x * 2^-shift`, safe against the standalone factor `2.0f64.powi(-shift)`
/// underflowing to zero for a `shift` beyond the smallest subnormal
/// double's exponent magnitude (~1074). See the call site in
/// [`bigrat_to_f64`] for why that matters.
fn scale_by_neg_pow2(mut x: f64, mut shift: u32) -> f64 {
    // Comfortably within the normal double exponent range (max magnitude
    // ~1022), so each chunk multiply never underflows/overflows on its own.
    const SAFE_SHIFT: u32 = 1000;
    while shift > SAFE_SHIFT {
        x *= 2.0f64.powi(-(SAFE_SHIFT as i32));
        shift -= SAFE_SHIFT;
    }
    x * 2.0f64.powi(-(shift as i32))
}
