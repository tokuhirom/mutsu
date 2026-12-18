//! The gcd of two big integers, by Lehmer's algorithm.
//!
//! `num-integer`'s `BigInt::gcd` is Stein's binary gcd: one shift and one
//! subtraction of the full numbers per bit, so a gcd of two n-word numbers
//! costs about 64·n² word operations. Every Rat and FatRat result is reduced
//! by a gcd, and exact arithmetic on fractions a thousand digits wide (Raku++'s
//! `pi` kernel under `$*RAT-OVERFLOW = FatRat`) spent most of its time there.
//!
//! Lehmer's algorithm (Knuth, TAOCP vol. 2, 4.5.2, Algorithm L) runs the
//! Euclidean steps on the leading 63 bits of both numbers in machine words,
//! for as long as they provably agree with the steps on the full numbers, and
//! then applies them all at once as one linear combination. Each pass over
//! the full numbers removes about a word, so a gcd costs about n² word
//! operations.

use num_bigint::{BigInt, BigUint};
use num_integer::Integer;
use num_traits::{ToPrimitive, Zero};

/// Below this many bits the smaller operand goes to the plain gcd: a single
/// machine word (or two) gains nothing from Lehmer's cosequences.
const LEHMER_MIN_BITS: u64 = 128;

/// The non-negative gcd of `a` and `b`, as `a.gcd(b)` answers it.
// Cost: O(n²), n = words of the larger operand.
pub fn big_gcd(a: &BigInt, b: &BigInt) -> BigInt {
    if a.bits().max(b.bits()) < LEHMER_MIN_BITS {
        return a.gcd(b);
    }
    BigInt::from(lehmer_gcd(a.magnitude().clone(), b.magnitude().clone()))
}

/// `a · x − b · y` style combination `p·a + q·b` with the cosequence
/// coefficients of one Lehmer pass, whose result is known non-negative.
// Cost: O(n), n = words of `a`.
fn combine(a: &BigUint, b: &BigUint, p: i128, q: i128) -> BigUint {
    let term = |v: &BigUint, c: i128| v * BigUint::from(c.unsigned_abs());
    match (p >= 0, q >= 0) {
        (true, true) => term(a, p) + term(b, q),
        (true, false) => term(a, p) - term(b, q),
        (false, true) => term(b, q) - term(a, p),
        // A cosequence never has two negative coefficients.
        (false, false) => unreachable!("Lehmer cosequence with two negative coefficients"),
    }
}

// Cost: O(n²), n = words of the larger operand.
fn lehmer_gcd(mut u: BigUint, mut v: BigUint) -> BigUint {
    if u < v {
        std::mem::swap(&mut u, &mut v);
    }
    while v.bits() >= LEHMER_MIN_BITS {
        // The leading 63 bits of `u`, and `v` shifted the same way.
        let shift = u.bits() - 63;
        let mut x = i128::from(bits_at(&u, shift));
        let mut y = i128::from(bits_at(&v, shift));
        let (mut a, mut b, mut c, mut d) = (1i128, 0i128, 0i128, 1i128);
        // Algorithm L, step L2-L3: the single-precision quotients agree while
        // both bounds give the same `q`.
        while y + c != 0 && y + d != 0 {
            let q = (x + a) / (y + c);
            if q != (x + b) / (y + d) {
                break;
            }
            (a, c) = (c, a - q * c);
            (b, d) = (d, b - q * d);
            (x, y) = (y, x - q * y);
        }
        if b == 0 {
            // No step was certain: one full-precision Euclidean step.
            let r = &u % &v;
            u = v;
            v = r;
        } else {
            let nu = combine(&u, &v, a, b);
            let nv = combine(&u, &v, c, d);
            u = nu;
            v = nv;
        }
    }
    // `v` fits in two words: one division brings `u` down to it too, and
    // the rest runs in machine words. (The binary gcd of a long `u` and a
    // short `v` would shift all of `u` once per bit.)
    if v.is_zero() {
        return u;
    }
    let r = &u % &v;
    let (Some(mut x), Some(mut y)) = (v.to_u128(), r.to_u128()) else {
        return v.gcd(&r);
    };
    while y != 0 {
        (x, y) = (y, x % y);
    }
    BigUint::from(x)
}

/// The 63 bits of `n` from bit `shift` up (fewer when `n` is shorter): two
/// of its 64-bit words, read in place.
// Cost: O(1).
fn bits_at(n: &BigUint, shift: u64) -> u64 {
    let word = (shift / 64) as usize;
    let bit = shift % 64;
    let mut digits = n.iter_u64_digits().skip(word);
    let lo = digits.next().unwrap_or(0);
    let hi = digits.next().unwrap_or(0);
    let wide = (u128::from(hi) << 64) | u128::from(lo);
    ((wide >> bit) as u64) & (u64::MAX >> 1)
}

#[cfg(test)]
mod tests {
    use super::*;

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
