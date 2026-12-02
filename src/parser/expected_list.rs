//! The descriptions a parse error carries, stored without a heap allocation
//! for the usual zero or one of them (#19807).
//!
//! A backtracking parser builds a [`super::parse_result::PError`] for every
//! alternative it rejects, and most of those are thrown away when a later
//! alternative matches: a 66-line script made ~1,500 of them on a parse that
//! succeeded. Each one held its single description (`PError::expected("x")`)
//! in a one-element `Vec`, so every rejected alternative paid a heap
//! allocation and a free on the success path. [`Expected`] keeps one
//! description inline and only spills to a `Vec` when a second one is added.
//!
//! It derefs to the slice of descriptions, so every reader (`.iter()`,
//! `.first()`, `.join(..)`, `&err.messages` passed as a slice) is unchanged,
//! and the order of the descriptions -- which decides the rendered message --
//! is exactly what the `Vec` held.

use std::borrow::Cow;

/// One description of an expected alternative.
pub(crate) type Description = Cow<'static, str>;

#[derive(Debug, Clone, Default)]
enum Repr {
    #[default]
    Empty,
    One(Description),
    Many(Vec<Description>),
}

/// The ordered descriptions of a parse error (see the module docs).
#[derive(Debug, Clone, Default)]
pub(crate) struct Expected(Repr);

impl Expected {
    /// A list holding just `first`.
    // Cost: O(1), no allocation.
    #[inline]
    pub(crate) fn one(first: Description) -> Self {
        Expected(Repr::One(first))
    }

    /// An empty list with room for `n` descriptions: inline when `n` is at
    /// most one.
    // Cost: O(1); one allocation when n > 1.
    pub(crate) fn with_capacity(n: usize) -> Self {
        if n > 1 {
            Expected(Repr::Many(Vec::with_capacity(n)))
        } else {
            Expected(Repr::Empty)
        }
    }

    /// Append `item`, spilling to a `Vec` for a second description.
    // Cost: O(1) amortized.
    pub(crate) fn push(&mut self, item: Description) {
        match std::mem::take(&mut self.0) {
            Repr::Empty => self.0 = Repr::One(item),
            Repr::One(first) => self.0 = Repr::Many(vec![first, item]),
            Repr::Many(mut all) => {
                all.push(item);
                self.0 = Repr::Many(all);
            }
        }
    }
}

impl std::ops::Deref for Expected {
    type Target = [Description];

    // Cost: O(1).
    #[inline]
    fn deref(&self) -> &[Description] {
        match &self.0 {
            Repr::Empty => &[],
            Repr::One(first) => std::slice::from_ref(first),
            Repr::Many(all) => all,
        }
    }
}

impl std::ops::DerefMut for Expected {
    // Cost: O(1).
    #[inline]
    fn deref_mut(&mut self) -> &mut [Description] {
        match &mut self.0 {
            Repr::Empty => &mut [],
            Repr::One(first) => std::slice::from_mut(first),
            Repr::Many(all) => all,
        }
    }
}

impl From<Vec<Description>> for Expected {
    // Cost: O(1); a list of at most one description gives its buffer back.
    fn from(mut all: Vec<Description>) -> Self {
        match all.len() {
            0 => Expected(Repr::Empty),
            1 => Expected(Repr::One(all.pop().expect("one description"))),
            _ => Expected(Repr::Many(all)),
        }
    }
}

impl FromIterator<Description> for Expected {
    // Cost: O(n), n = descriptions.
    fn from_iter<I: IntoIterator<Item = Description>>(iter: I) -> Self {
        let mut out = Expected::default();
        for item in iter {
            out.push(item);
        }
        out
    }
}

impl Extend<Description> for Expected {
    // Cost: O(n), n = descriptions added.
    fn extend<I: IntoIterator<Item = Description>>(&mut self, iter: I) {
        for item in iter {
            self.push(item);
        }
    }
}

/// The owned descriptions of an [`Expected`], in order.
pub(crate) enum IntoIter {
    One(Option<Description>),
    Many(std::vec::IntoIter<Description>),
}

impl Iterator for IntoIter {
    type Item = Description;

    // Cost: O(1).
    fn next(&mut self) -> Option<Description> {
        match self {
            IntoIter::One(first) => first.take(),
            IntoIter::Many(all) => all.next(),
        }
    }
}

impl IntoIterator for Expected {
    type Item = Description;
    type IntoIter = IntoIter;

    // Cost: O(1).
    fn into_iter(self) -> IntoIter {
        match self.0 {
            Repr::Empty => IntoIter::One(None),
            Repr::One(first) => IntoIter::One(Some(first)),
            Repr::Many(all) => IntoIter::Many(all.into_iter()),
        }
    }
}

impl<'a> IntoIterator for &'a Expected {
    type Item = &'a Description;
    type IntoIter = std::slice::Iter<'a, Description>;

    // Cost: O(1).
    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn texts(e: &Expected) -> Vec<&str> {
        e.iter().map(|d| d.as_ref()).collect()
    }

    #[test]
    fn keeps_order_through_every_representation() {
        let mut e = Expected::default();
        assert!(e.is_empty());
        e.push("a".into());
        assert_eq!(texts(&e), ["a"]);
        e.push("b".into());
        e.push("c".into());
        assert_eq!(texts(&e), ["a", "b", "c"]);
        assert_eq!(e.join(" or "), "a or b or c");
        let owned: Vec<Description> = e.clone().into_iter().collect();
        assert_eq!(owned, ["a", "b", "c"]);
    }

    #[test]
    fn from_vec_and_iter_agree() {
        for n in 0..4 {
            let v: Vec<Description> = (0..n).map(|i| Cow::Owned(i.to_string())).collect();
            let a = Expected::from(v.clone());
            let b: Expected = v.clone().into_iter().collect();
            assert_eq!(&a[..], &v[..]);
            assert_eq!(&b[..], &v[..]);
            assert_eq!(a.into_iter().collect::<Vec<_>>(), v);
        }
    }

    #[test]
    fn one_description_is_inline() {
        let e = Expected::one("x".into());
        assert!(matches!(e.0, Repr::One(_)));
        assert_eq!(e.first().map(|d| d.as_ref()), Some("x"));
    }
}
