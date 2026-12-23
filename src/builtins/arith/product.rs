//! The product of a list of `Int`s, for the folds that multiply a whole list
//! (`[*] @a`, `@a.reduce(&[*])`).

use crate::value::{Value, ValueView};
use num_bigint::{BigInt, BigUint, Sign};
use num_traits::One;

/// Words multiplied one by one into each leaf of the product tree. Up to this
/// size a word-by-word product is as cheap as a balanced one.
const LEAF_WORDS: usize = 32;

/// `items[0] * items[1] * ...` when every item is a plain `Int`; `None` when
/// one is anything else (the caller folds with the `*` operator then). The
/// empty product is 1.
///
/// Folding left to right multiplies an ever longer number by one word and
/// writes a new number each time, which is quadratic in the result's length.
/// Integer multiplication is associative, so the factors are first gathered
/// into machine words, the words into short numbers, and those are multiplied
/// pairwise: both sides of each large multiplication have about the same
/// length, where num-bigint is subquadratic (#23242).
// Cost: O(e + M(w) log w), e = items, w = 64-bit words of the result, M(w) = the
// cost of multiplying two w-word numbers. Rakudo: O(e * w).
pub(crate) fn int_product(items: &[Value]) -> Option<Value> {
    let mut negative = false;
    let mut word: u64 = 1;
    let mut words: Vec<u64> = Vec::new();
    let mut parts: Vec<BigUint> = Vec::new();
    for item in items {
        let item = item.deref_container();
        match item.view() {
            ValueView::Int(i) => {
                negative ^= i < 0;
                let factor = i.unsigned_abs();
                match word.checked_mul(factor) {
                    Some(product) => word = product,
                    None => {
                        words.push(word);
                        word = factor;
                    }
                }
            }
            ValueView::BigInt(n) => {
                negative ^= n.sign() == Sign::Minus;
                parts.push(n.magnitude().clone());
            }
            _ => return None,
        }
    }
    if words.is_empty() && parts.is_empty() {
        return Some(signed(negative, BigUint::from(word)));
    }
    words.push(word);
    parts.extend(words.chunks(LEAF_WORDS).map(|leaf| {
        leaf.iter()
            .fold(BigUint::one(), |product, &word| product * word)
    }));
    while parts.len() > 1 {
        let mut pairs = parts.into_iter();
        let mut next = Vec::with_capacity(pairs.len().div_ceil(2));
        while let Some(left) = pairs.next() {
            next.push(match pairs.next() {
                Some(right) => left * right,
                None => left,
            });
        }
        parts = next;
    }
    Some(signed(negative, parts.pop()?))
}

/// `magnitude`, negated when `negative`, as an `Int`.
// Cost: O(w), w = 64-bit words of `magnitude`.
fn signed(negative: bool, magnitude: BigUint) -> Value {
    let sign = if negative { Sign::Minus } else { Sign::Plus };
    // `from_biguint` gives a zero magnitude no sign.
    Value::from_bigint(BigInt::from_biguint(sign, magnitude))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fold(items: &[BigInt]) -> Value {
        Value::from_bigint(items.iter().fold(BigInt::one(), |product, n| product * n))
    }

    #[test]
    fn agrees_with_the_left_fold() {
        let big = BigInt::from(u64::MAX) * BigInt::from(u64::MAX);
        let edges = [1, -1, 2, -7, i64::MAX, i64::MIN, 1 << 32];
        for len in 0..200 {
            let numbers: Vec<BigInt> = (0..len)
                .map(|i: usize| match i % 11 {
                    10 => -&big,
                    k if k < edges.len() => BigInt::from(edges[k]),
                    _ => BigInt::from(i),
                })
                .collect();
            let items: Vec<Value> = numbers.iter().cloned().map(Value::from_bigint).collect();
            assert_eq!(int_product(&items), Some(fold(&numbers)), "{len} factors");
        }
    }

    #[test]
    fn other_values_are_left_to_the_operator() {
        let items = [Value::int(2), Value::num(3.0)];
        assert_eq!(int_product(&items), None);
        assert_eq!(int_product(&[Value::int(2), Value::TRUE]), None);
    }
}
