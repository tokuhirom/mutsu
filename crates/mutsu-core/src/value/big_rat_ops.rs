//! Exact `+ - * /` of two reduced big fractions, reduced on the small
//! operands (Knuth, TAOCP 4.5.1, after Henrici) (#22603).
//!
//! The textbook way forms `a·d + c·b` over `b·d` and divides out their gcd,
//! a gcd of the two largest numbers in the computation. When both operands
//! are already in lowest terms, which every `Rat`, `FatRat` and `Int` value
//! is, the common factors can only come from where the operands meet:
//!
//! - `a/b ± c/d`: with `g = gcd(b, d)`, `t = a·(d/g) ± c·(b/g)` shares with
//!   the denominator `(b/g)·d` only factors of `g`, so the result is
//!   `(t/h) / ((b/g)·(d/h))` with `h = gcd(t, g)`. When `g` is 1 (as for
//!   coprime denominators) no other gcd is needed.
//! - `a/b · c/d`: the result is `((a/g1)·(c/g2)) / ((b/g2)·(d/g1))` with
//!   `g1 = gcd(a, d)` and `g2 = gcd(c, b)`, gcds of the inputs rather than
//!   of the products.
//!
//! The answer is the same reduced fraction either way; only the sizes of
//! the gcd operands change.

use num_bigint::BigInt;
use num_traits::{One, Signed, Zero};

/// The arithmetic operation of [`reduced_big_rat_op`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BigRatOp {
    Add,
    Sub,
    Mul,
    Div,
}

/// `a/b OP c/d` in lowest terms with a positive denominator, for operands
/// in lowest terms with positive denominators. `None` when a denominator is
/// not positive or a division is by zero: the caller's general path keeps
/// those cases (`Inf`, `NaN`, division-by-zero failures).
// Cost: two gcds of operand-sized numbers and the products, instead of one
// gcd of the product-sized numerator and denominator.
pub fn reduced_big_rat_op(
    op: BigRatOp,
    a: &BigInt,
    b: &BigInt,
    c: &BigInt,
    d: &BigInt,
) -> Option<(BigInt, BigInt)> {
    if !b.is_positive() || !d.is_positive() {
        return None;
    }
    match op {
        BigRatOp::Add => Some(add_reduced(a, b, c, d, false)),
        BigRatOp::Sub => Some(add_reduced(a, b, c, d, true)),
        BigRatOp::Mul => Some(mul_reduced(a, b, c, d)),
        BigRatOp::Div => {
            if c.is_zero() {
                return None;
            }
            // a/b ÷ c/d = a/b · d/c, with the sign moved to the numerator.
            if c.is_negative() {
                Some(mul_reduced(a, b, &-d, &-c))
            } else {
                Some(mul_reduced(a, b, d, c))
            }
        }
    }
}

// Cost: one gcd of the denominators, one of the numerator with their gcd.
fn add_reduced(a: &BigInt, b: &BigInt, c: &BigInt, d: &BigInt, sub: bool) -> (BigInt, BigInt) {
    let g = super::big_gcd::big_gcd(b, d);
    if g.is_one() {
        let (ad, cb) = (a * d, c * b);
        let t = if sub { ad - cb } else { ad + cb };
        if t.is_zero() {
            return (t, BigInt::one());
        }
        return (t, b * d);
    }
    let b_g = b / &g;
    let d_g = d / &g;
    let (ad, cb) = (a * &d_g, c * &b_g);
    let t = if sub { ad - cb } else { ad + cb };
    if t.is_zero() {
        return (t, BigInt::one());
    }
    let h = super::big_gcd::big_gcd(&t, &g);
    if h.is_one() {
        (t, b_g * d)
    } else {
        (t / &h, b_g * (d / h))
    }
}

// Cost: two gcds of a numerator with the other operand's denominator.
fn mul_reduced(a: &BigInt, b: &BigInt, c: &BigInt, d: &BigInt) -> (BigInt, BigInt) {
    if a.is_zero() || c.is_zero() {
        return (BigInt::zero(), BigInt::one());
    }
    let g1 = super::big_gcd::big_gcd(a, d);
    let g2 = super::big_gcd::big_gcd(c, b);
    let (a, d) = if g1.is_one() {
        (a.clone(), d.clone())
    } else {
        (a / &g1, d / &g1)
    };
    let (c, b) = if g2.is_one() {
        (c.clone(), b.clone())
    } else {
        (c / &g2, b / &g2)
    };
    (a * c, b * d)
}

#[cfg(test)]
mod tests {
    use super::{BigRatOp, reduced_big_rat_op};
    use num_bigint::BigInt;
    use num_integer::Integer;
    use num_traits::{Signed, Zero};

    fn reduce(n: BigInt, d: BigInt) -> (BigInt, BigInt) {
        if n.is_zero() {
            return (n, BigInt::from(1));
        }
        let g = n.gcd(&d);
        let (mut n, mut d) = (n / &g, d / &g);
        if d.is_negative() {
            n = -n;
            d = -d;
        }
        (n, d)
    }

    fn textbook(op: BigRatOp, a: &BigInt, b: &BigInt, c: &BigInt, d: &BigInt) -> (BigInt, BigInt) {
        match op {
            BigRatOp::Add => reduce(a * d + c * b, b * d),
            BigRatOp::Sub => reduce(a * d - c * b, b * d),
            BigRatOp::Mul => reduce(a * c, b * d),
            BigRatOp::Div => reduce(a * d, b * c),
        }
    }

    #[test]
    fn agrees_with_the_textbook_reduction() {
        let mut seed = 0x2545_F491_4F6C_DD1Du64;
        let mut next = |limit: u64| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            seed % limit
        };
        let shared = [1u64, 2, 6, 30, 210, 2310, 1 << 20];
        for round in 0..4000 {
            let big = BigInt::from(10u8).pow(if round % 2 == 0 { 3 } else { 40 });
            let s1 = BigInt::from(shared[next(7) as usize]);
            let s2 = BigInt::from(shared[next(7) as usize]);
            let (a, b) = reduce(
                (BigInt::from(next(1_000_000)) - 500_000) * &big * &s1,
                (BigInt::from(next(1_000_000)) + 1) * &s2,
            );
            let (c, d) = reduce(
                (BigInt::from(next(1_000_000)) - 500_000) * &s2,
                (BigInt::from(next(1_000_000)) + 1) * &big * &s1,
            );
            for op in [BigRatOp::Add, BigRatOp::Sub, BigRatOp::Mul, BigRatOp::Div] {
                let got = reduced_big_rat_op(op, &a, &b, &c, &d);
                if op == BigRatOp::Div && c.is_zero() {
                    assert!(got.is_none());
                    continue;
                }
                assert_eq!(
                    got,
                    Some(textbook(op, &a, &b, &c, &d)),
                    "{op:?} {a}/{b} {c}/{d}"
                );
            }
        }
    }

    #[test]
    fn declines_a_zero_denominator() {
        let one = BigInt::from(1);
        let zero = BigInt::from(0);
        assert!(reduced_big_rat_op(BigRatOp::Add, &one, &zero, &one, &one).is_none());
        assert!(reduced_big_rat_op(BigRatOp::Div, &one, &one, &zero, &one).is_none());
    }
}
