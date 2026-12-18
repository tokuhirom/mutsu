//! Greatest common divisor of big integers by Lehmer's algorithm (#22603).
//!
//! num-bigint's `Integer::gcd` is a binary (Stein) gcd: one shift or one
//! subtraction per bit, so O(n²) bit operations on n-bit operands. Reducing
//! a FatRat of a thousand digits spent ~730k instructions there. Lehmer's
//! algorithm (Knuth, TAOCP 4.5.2, Algorithm L) runs Euclid's steps on the
//! leading 64 bits in machine words, collecting the quotients into a 2x2
//! cofactor matrix, and then applies the matrix to the full operands in one
//! pass over the 64-bit words: up to 62 bits of reduction per O(n) pass
//! instead of one bit.
//!
//! Correctness does not depend on the word-level quotients being right: the
//! cofactor matrix always has determinant ±1, so the transformed pair has
//! the same gcd as the old one. Collins' test below keeps the quotients
//! right, which is what guarantees progress; a pass that would not shrink
//! the larger operand falls back to one full division step.

use num_bigint::{BigInt, BigUint};
use num_integer::Integer;
use num_traits::Zero;

/// Little-endian 64-bit words of a magnitude, no trailing zero word.
type Words = Vec<u64>;

/// `gcd(a, b)`, never negative; `gcd(0, 0) == 0`. The same value as
/// `num_integer::Integer::gcd`.
// Cost: O(n²/w) word operations, n = bits of the larger operand, w = 64.
pub fn big_gcd(a: &BigInt, b: &BigInt) -> BigInt {
    BigInt::from(biguint_gcd(a.magnitude(), b.magnitude()))
}

/// [`big_gcd`] of two magnitudes.
// Cost: O(n²/w) word operations, n = bits of the larger operand, w = 64.
pub fn biguint_gcd(a: &BigUint, b: &BigUint) -> BigUint {
    // A small operand: one division brings the other one down to its size,
    // and num-bigint's own gcd is as good as anything on two small ones. (A
    // binary gcd of a small and a huge operand shifts the huge one bit by
    // bit, the very cost this module avoids.)
    if a.bits() <= 128 || b.bits() <= 128 {
        return small_gcd(a, b);
    }
    let mut a: Words = a.to_u64_digits();
    let mut b: Words = b.to_u64_digits();
    if less(&a, &b) {
        std::mem::swap(&mut a, &mut b);
    }
    let mut next_a = Vec::with_capacity(a.len());
    let mut next_b = Vec::with_capacity(a.len());
    while b.len() > 2 {
        if lehmer_pass(&a, &b, &mut next_a, &mut next_b) {
            std::mem::swap(&mut a, &mut next_a);
            std::mem::swap(&mut b, &mut next_b);
        } else {
            // One full division step: (a, b) <- (b, a mod b).
            let r = to_biguint(&a) % to_biguint(&b);
            a = std::mem::replace(&mut b, r.to_u64_digits());
        }
        if less(&a, &b) {
            std::mem::swap(&mut a, &mut b);
        }
    }
    small_gcd(&to_biguint(&a), &to_biguint(&b))
}

/// `gcd(a, b)` when one operand fits in 128 bits: reduce the other modulo
/// it first.
// Cost: O(n), n = words of the larger operand.
fn small_gcd(a: &BigUint, b: &BigUint) -> BigUint {
    let (big, small) = if a < b { (b, a) } else { (a, b) };
    if small.is_zero() {
        return big.clone();
    }
    small.gcd(&(big % small))
}

/// The magnitude `words` stand for.
// Cost: O(n), n = words.
fn to_biguint(words: &[u64]) -> BigUint {
    let mut halves = Vec::with_capacity(words.len() * 2);
    for &w in words {
        halves.push(w as u32);
        halves.push((w >> 32) as u32);
    }
    BigUint::new(halves)
}

/// Whether the magnitude `a` is below `b` (both trimmed).
// Cost: O(n), n = words.
fn less(a: &[u64], b: &[u64]) -> bool {
    if a.len() != b.len() {
        return a.len() < b.len();
    }
    a.iter().rev().cmp(b.iter().rev()) == std::cmp::Ordering::Less
}

/// The 64 bits of `w` starting `shift` bits above bit 0 (missing bits are 0).
// Cost: O(1).
fn bits_at(w: &[u64], shift: u64) -> u64 {
    let word = (shift / 64) as usize;
    let off = shift % 64;
    let lo = w.get(word).copied().unwrap_or(0) >> off;
    let hi = if off == 0 {
        0
    } else {
        w.get(word + 1).copied().unwrap_or(0) << (64 - off)
    };
    lo | hi
}

/// Bound on a cofactor's magnitude, so that `p·a_i + q·b_i` plus a carry
/// fits an `i128` in [`combine_into`].
const COFACTOR_LIMIT: i128 = 1 << 62;

/// One Lehmer pass over `a >= b`, both longer than two words: writes the
/// pair the word-level Euclid steps on the leading 64 bits lead to into
/// `out_a`/`out_b` and returns `true`, or returns `false` when they decide no
/// quotient (the operands differ too much in size) or would not shrink `a`,
/// leaving the caller to take one full division step.
// Cost: O(n), n = words of `a`.
fn lehmer_pass(a: &[u64], b: &[u64], out_a: &mut Words, out_b: &mut Words) -> bool {
    let top = a.len() as u64 * 64 - u64::from(a[a.len() - 1].leading_zeros());
    let shift = top.saturating_sub(64);
    let mut x = i128::from(bits_at(a, shift));
    let mut y = i128::from(bits_at(b, shift));
    // Cofactors: the pair is (ca·a + cb·b, cc·a + cd·b).
    let (mut ca, mut cb, mut cc, mut cd): (i128, i128, i128, i128) = (1, 0, 0, 1);
    // Collins' condition (Knuth's step L2): the quotient of the leading
    // words is the true quotient when both bounds agree.
    while y + cc != 0 && y + cd != 0 {
        let q = quotient(x + ca, y + cc);
        if q != quotient(x + cb, y + cd) {
            break;
        }
        let (nc, nd) = (ca - q * cc, cb - q * cd);
        if nc.abs() >= COFACTOR_LIMIT || nd.abs() >= COFACTOR_LIMIT {
            break;
        }
        (ca, cb, cc, cd) = (cc, cd, nc, nd);
        (x, y) = (y, x - q * y);
    }
    if cb == 0 {
        return false;
    }
    combine_into(a, ca, b, cb, out_a)
        && combine_into(a, cc, b, cd, out_b)
        && less(out_a, a)
        && less(out_b, a)
}

/// `floor(n / d)` for the word-level Euclid step; the operands are almost
/// always non-negative and within a word, which a 64-bit division answers.
// Cost: O(1).
#[inline]
fn quotient(n: i128, d: i128) -> i128 {
    match (u64::try_from(n), u64::try_from(d)) {
        (Ok(n), Ok(d)) if d != 0 => i128::from(n / d),
        _ => n.div_euclid(d),
    }
}

/// Writes `p·a + q·b` into `out` and returns `true`, or returns `false` when
/// that is negative (the word-level steps went wrong; the caller divides).
/// `|p|, |q| < 2^62`.
// Cost: O(n), n = words of `a`.
fn combine_into(a: &[u64], p: i128, b: &[u64], q: i128, out: &mut Words) -> bool {
    out.clear();
    // Each product is one widening 64x64 multiply: the magnitudes are
    // below 2^62, so a product is below 2^126 and the sum of two with a
    // carry stays inside an i128.
    let (pm, qm) = (
        p.unsigned_abs() as u64 as u128,
        q.unsigned_abs() as u64 as u128,
    );
    let term = |m: u128, w: u64, negative: bool| -> i128 {
        let t = (m * w as u128) as i128;
        if negative { -t } else { t }
    };
    let mut carry: i128 = 0;
    let (b_full, b_rest) = (b.len().min(a.len()), &a[b.len().min(a.len())..]);
    for (&ai, &bi) in a.iter().zip(b.iter()).take(b_full) {
        let acc = term(pm, ai, p < 0) + term(qm, bi, q < 0) + carry;
        out.push(acc as u64);
        carry = acc >> 64;
    }
    for &ai in b_rest {
        let acc = term(pm, ai, p < 0) + carry;
        out.push(acc as u64);
        carry = acc >> 64;
    }
    if carry < 0 {
        return false;
    }
    if carry > 0 {
        out.push(carry as u64);
    }
    while out.last() == Some(&0) {
        out.pop();
    }
    true
}

#[cfg(test)]
mod tests {
    use super::*;
    use num_traits::One;

    /// A deterministic pseudo-random big integer of about `bits` bits.
    fn big(seed: &mut u64, bits: u64) -> BigUint {
        let mut n = BigUint::zero();
        for _ in 0..bits.div_ceil(64) {
            *seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            n = (n << 64u32) + BigUint::from(*seed);
        }
        n
    }

    #[test]
    fn matches_num_integer_gcd() {
        let mut seed = 42;
        for bits in [1, 63, 64, 65, 127, 128, 129, 200, 640, 3_000, 9_000] {
            for _ in 0..20 {
                let common = big(&mut seed, bits / 3 + 1);
                let a = big(&mut seed, bits) * &common;
                let b = big(&mut seed, bits / 2 + 1) * &common;
                assert_eq!(biguint_gcd(&a, &b), a.gcd(&b), "{bits} bits");
                assert_eq!(biguint_gcd(&b, &a), a.gcd(&b), "{bits} bits, swapped");
            }
        }
    }

    #[test]
    fn edge_cases() {
        let zero = BigUint::zero();
        let one = BigUint::one();
        let p = (BigUint::one() << 521u32) - 1u32; // a Mersenne prime
        assert_eq!(biguint_gcd(&zero, &zero), zero);
        assert_eq!(biguint_gcd(&p, &zero), p);
        assert_eq!(biguint_gcd(&zero, &p), p);
        assert_eq!(biguint_gcd(&p, &p), p);
        assert_eq!(biguint_gcd(&p, &one), one);
        assert_eq!(
            biguint_gcd(&(p.clone() * 6u32), &BigUint::from(4u32)),
            BigUint::from(2u32)
        );
        // Consecutive Fibonacci numbers: every quotient is 1.
        let (mut f0, mut f1) = (BigUint::zero(), BigUint::one());
        for _ in 0..3_000 {
            let f2 = &f0 + &f1;
            f0 = f1;
            f1 = f2;
        }
        assert_eq!(biguint_gcd(&f1, &f0), one);
        // Powers: 3^k + 1 and 2^m (the case rakupp measured).
        let a = num_traits::pow(BigUint::from(3u32), 3_000) + 1u32;
        let b = BigUint::one() << 4_750u32;
        assert_eq!(biguint_gcd(&a, &b), a.gcd(&b));
    }

    #[test]
    fn signed_wrapper() {
        let a = BigInt::from(-12) * BigInt::from(10).pow(50);
        let b = BigInt::from(18) * BigInt::from(10).pow(40);
        assert_eq!(big_gcd(&a, &b), a.gcd(&b));
        assert_eq!(big_gcd(&BigInt::zero(), &BigInt::from(-5)), BigInt::from(5));
    }

    fn pseudo_random_big(seed: &mut u64, words: usize) -> BigInt {
        let mut digits = Vec::with_capacity(words * 2);
        for _ in 0..words * 2 {
            *seed ^= *seed << 13;
            *seed ^= *seed >> 7;
            *seed ^= *seed << 17;
            digits.push(*seed as u32);
        }
        BigInt::from(BigUint::from_slice(&digits))
    }

    #[test]
    fn agrees_with_binary_gcd() {
        let mut seed = 0x9E37_79B9_7F4A_7C15u64;
        for words in [1usize, 2, 3, 5, 17, 60] {
            for _ in 0..20 {
                let g = pseudo_random_big(&mut seed, words.div_ceil(3));
                let a = pseudo_random_big(&mut seed, words) * &g;
                let b = -(pseudo_random_big(&mut seed, words + 1) * &g);
                assert_eq!(big_gcd(&a, &b), a.gcd(&b), "words={words}");
                assert_eq!(big_gcd(&b, &a), a.gcd(&b), "words={words}");
            }
        }
    }

    #[test]
    fn edge_operands() {
        let big = BigInt::from(1u8) << 500usize;
        assert_eq!(big_gcd(&big, &BigInt::zero()), big);
        assert_eq!(big_gcd(&BigInt::zero(), &big), big);
        assert_eq!(big_gcd(&big, &big), big);
        let odd = (BigInt::from(1u8) << 400usize) + 1;
        assert_eq!(big_gcd(&big, &odd), BigInt::from(1u8));
        let short = BigInt::from(3u64 * 5 * 7 * 11 * 13) * BigInt::from(u64::MAX);
        let long = (BigInt::from(1u8) << 900usize) * 13 * 7 + &short * 1000;
        assert_eq!(big_gcd(&long, &short), long.gcd(&short));
        assert_eq!(big_gcd(&short, &long), long.gcd(&short));
        let p = (BigInt::from(1u8) << 300usize) - 1;
        assert_eq!(big_gcd(&(&p * 7), &(&p * 11)), p);
    }
}
