//! Exact structural comparison of values that derive `Hash` but cannot derive
//! `PartialEq` (`ParamDef`, which embeds `Expr`).

use std::hash::{Hash, Hasher};

/// A `Hasher` that keeps everything it is fed instead of digesting it.
#[derive(Default)]
struct Recorder(Vec<u8>);

impl Hasher for Recorder {
    fn write(&mut self, bytes: &[u8]) {
        self.0.extend_from_slice(bytes);
    }

    /// Required by the trait; `same_structure` compares the bytes themselves.
    fn finish(&self) -> u64 {
        self.0.len() as u64
    }
}

/// Whether `a` and `b` feed the same bytes to a hasher, so two different
/// values never pass as equal by a digest collision (a part that hashes itself
/// by a digest, a host object, is compared by that digest). What their `Hash`
/// leaves out, such as a source span, is not compared.
// Cost: O(n), n = size of the two values.
pub(super) fn same_structure<T: Hash + ?Sized>(a: &T, b: &T) -> bool {
    let (mut left, mut right) = (Recorder::default(), Recorder::default());
    a.hash(&mut left);
    b.hash(&mut right);
    left.0 == right.0
}

#[cfg(test)]
mod tests {
    use super::same_structure;

    #[test]
    fn tells_apart_what_a_concatenation_would_merge() {
        assert!(same_structure(&["ab", "c"][..], &["ab", "c"][..]));
        assert!(!same_structure(&["ab", "c"][..], &["a", "bc"][..]));
        assert!(!same_structure(&[Some(1)][..], &[None::<i32>][..]));
        assert!(!same_structure(&["a"][..], &["a", ""][..]));
    }
}
