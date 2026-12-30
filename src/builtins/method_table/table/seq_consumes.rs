//! Which methods consume a `Seq` receiver, read from the rows (ADR-21132 D3).
//!
//! A `Seq` is single-use: a method that takes its iterator (`map`, `head`,
//! `List`, `sum`) consumes it, and a second such call raises
//! `X::Seq::Consumed` unless the `Seq` is cached. The row a `Seq` receiver
//! resolves a method to declares this with [`RowFlags::CONSUMES`]; the
//! consumption step asks [`seq_consumes`] instead of keeping a list of names.
//!
//! **The default is not consuming**: a method that merely needs the elements
//! reifies and leaves the `Seq` usable. Measured against `raku`
//! (docs/adr/0034 §1.4); pinned by
//! `t/collections/lazy-seq/seq-consumption-matrix.t`.
//!
//! `Seq.list` (lowercase) deliberately carries no flag: mutsu's parser
//! desugars the array-context deref `@$s` to the same method name an explicit
//! `.list()` uses (`src/parser/primary/var/sigil_vars.rs`), but raku's `@$s`
//! never consumes while an explicit `.list` does. `OpCode::ConsumeReifiedSeq`
//! consumes the explicit call before dispatch, and
//! `reify_or_consume_seq_target` keeps its own policy for the rest.

use super::{ALL, NAMES, RowFlags, rows_named};

/// The owners a `Seq` receiver resolves a method on, most-derived first:
/// Rakudo's `Seq` MRO (`Seq`, `Cool`, `Any`, `Mu`), with the roles `Seq`
/// composes (`Iterable`, `Sequence`, `PositionalBindFailover`) counted as its
/// own methods.
pub(super) const SEQ_OWNERS: &[&str] = &[
    "Seq",
    "Iterable",
    "Sequence",
    "PositionalBindFailover",
    "Cool",
    "Any",
    "Mu",
];

/// Whether calling `method` on a `Seq` consumes it: the rows of the first
/// owner in [`SEQ_OWNERS`] that declares `method` carry
/// [`RowFlags::CONSUMES`]. A name no such owner declares does not consume.
// Cost: O(log N) to find the name, N = distinct row names, then a memo read.
pub(crate) fn seq_consumes(method: &str) -> bool {
    seq_flags(method).contains(RowFlags::CONSUMES)
}

/// Whether `method` answers a `Seq` without reifying it (ADR-21132 D3): the
/// rows a `Seq` resolves it to carry [`RowFlags::LAZY_OK`] (`is-lazy`,
/// `cache`, the identity methods `WHICH`, `defined`, `isa`, ...).
// Cost: O(log N) to find the name, N = distinct row names, then a memo read.
pub(crate) fn seq_lazy_ok(method: &str) -> bool {
    seq_flags(method).contains(RowFlags::LAZY_OK)
}

/// Whether `method` iterates a `Seq` receiver with `pull-one` rather than
/// reifying it as a List: the rows a `Seq` resolves it to carry
/// [`RowFlags::PULL_ONE`] (`sum`, `join`, `min`, `gist`, the QuantHash and
/// Hash coercions, ...). Measured against rakudo 2026.09 with a counting
/// iterator (#17628).
// Cost: O(log N) to find the name, N = distinct row names, then a memo read.
pub(crate) fn seq_pulls_one(method: &str) -> bool {
    seq_flags(method).contains(RowFlags::PULL_ONE)
}

/// The owner whose rows a `Seq` receiver resolves `method` to: the first
/// owner in [`SEQ_OWNERS`] that declares it. `None` for a name no such owner
/// declares. The `Seq` touches (`seq_touch`) are registered by this owner.
// Cost: O(log N) to find the name, N = distinct row names, then O(o * k) as
// [`seq_rows`]; callers memoize.
pub(crate) fn seq_resolved_owner(method: &str) -> Option<&'static str> {
    let name = NAMES.binary_search(method).ok()?;
    seq_rows(name).next().map(|row| row.owner())
}

/// Whether no row a `Seq` resolves `method` to takes `given` positional
/// arguments. `false` for a method without rows.
// Cost: O(log N) to find the name, N = distinct row names, then O(o * k) as
// [`seq_rows`].
pub(crate) fn seq_refuses_arity(method: &str, given: usize) -> bool {
    let Ok(name) = NAMES.binary_search(method) else {
        return false;
    };
    // A slurpy row is registered up to 7.
    let given = u8::try_from(given.min(7)).unwrap_or(7);
    let mut rows = seq_rows(name).peekable();
    rows.peek().is_some() && !rows.any(|row| row.arities().contains(&given))
}

/// The flags the rows a `Seq` resolves `method` to agree on (the tests pin
/// that they agree on each of [`SEQ_FLAGS`]). Every consuming method call on
/// a `Seq` asks up to three of these, so the answer is one hash probe into
/// the names that carry a flag rather than a binary search of every name.
///
/// A row that carries one of the flags is one a `Seq` resolves its name to
/// (`seq_flag_rows_are_reached_by_a_seq`), so the flagged rows alone say it.
// Cost: O(|method|) to hash the name; the first call is O(r), r = rows.
fn seq_flags(method: &str) -> RowFlags {
    static FLAGGED: std::sync::OnceLock<rustc_hash::FxHashMap<&'static str, RowFlags>> =
        std::sync::OnceLock::new();
    FLAGGED
        .get_or_init(|| {
            let mut flagged = rustc_hash::FxHashMap::default();
            for row in ALL.iter() {
                for &flag in SEQ_FLAGS {
                    if row.flags.contains(flag) {
                        let flags = flagged.entry(row.name()).or_insert(RowFlags::NONE);
                        *flags = flags.or(flag);
                    }
                }
            }
            flagged
        })
        .get(method)
        .copied()
        .unwrap_or(RowFlags::NONE)
}

/// The flags that describe what a method does to a `Seq` receiver.
const SEQ_FLAGS: &[RowFlags] = &[RowFlags::CONSUMES, RowFlags::LAZY_OK, RowFlags::PULL_ONE];

/// The rows of `NAMES[name]` that a `Seq` receiver resolves to: those of the
/// first owner in [`SEQ_OWNERS`] declaring it, leaving out deferral bases.
// Cost: O(o * k), o = |SEQ_OWNERS|, k = rows named `NAMES[name]`.
pub(super) fn seq_rows(name: usize) -> impl Iterator<Item = &'static super::PackedRow> {
    fn declared(
        name: usize,
        owner: &'static str,
    ) -> impl Iterator<Item = &'static super::PackedRow> {
        rows_named(name)
            .iter()
            .map(|&id| &ALL[usize::from(id)])
            .filter(move |row| row.owner() == owner && !row.flags.contains(RowFlags::DEFERRAL_BASE))
    }
    let owner = SEQ_OWNERS
        .iter()
        .copied()
        .find(|&owner| declared(name, owner).next().is_some());
    owner
        .into_iter()
        .flat_map(move |owner| declared(name, owner))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every row of a name on the owner a `Seq` resolves it to agrees on
    /// each of [`SEQ_FLAGS`]: the flag is the
    /// method's, not one arity's or one handler kind's (a pure row and its
    /// interpreter twin).
    #[test]
    fn seq_flags_are_set_on_every_row_of_the_resolved_owner() {
        for &flag in SEQ_FLAGS {
            for (name, method) in NAMES.iter().enumerate() {
                let flags: Vec<bool> = seq_rows(name).map(|row| row.flags.contains(flag)).collect();
                assert!(
                    flags.iter().all(|&f| f == flags[0]),
                    "`{method}`: the rows a Seq resolves it to disagree on {flag:?}"
                );
            }
        }
    }

    /// A [`RowFlags::CONSUMES`] or [`RowFlags::LAZY_OK`] row is one a `Seq`
    /// receiver resolves to: the flag on a row an earlier owner shadows, or
    /// on an owner outside the `Seq` MRO, would never be read.
    #[test]
    fn seq_flag_rows_are_reached_by_a_seq() {
        for row in ALL.iter() {
            if !SEQ_FLAGS.iter().any(|&flag| row.flags.contains(flag)) {
                continue;
            }
            let name = NAMES
                .binary_search(row.name())
                .expect("a row's name is listed");
            assert!(
                seq_rows(name).any(|r| std::ptr::eq(r, row)),
                "{}.{} carries a Seq flag but a Seq does not resolve to it",
                row.owner(),
                row.name()
            );
        }
    }

    /// The methods a `Seq` consumes (the list the rows replaced;
    /// `t/collections/lazy-seq/seq-consumption-matrix.t` pins the behaviour),
    /// and some it does not.
    #[test]
    fn seq_consumption_matrix() {
        for method in [
            "iterator",
            "List",
            "Array",
            "eager",
            "flat",
            "sort",
            "reverse",
            "join",
            "head",
            "tail",
            "first",
            "sum",
            "min",
            "max",
            "minmax",
            "map",
            "grep",
            "pick",
            "roll",
            "unique",
            "repeated",
            "squish",
            "kv",
            "pairs",
            "antipairs",
            "values",
            "keys",
            "Slip",
            "Set",
            "SetHash",
            "Bag",
            "BagHash",
            "Mix",
            "MixHash",
            "hyper",
            "race",
            "lazy",
            "sink",
            "classify",
            "categorize",
            "produce",
            "rotor",
            "batch",
            "reduce",
            "combinations",
            "permutations",
            "skip",
            "any",
            "all",
            "one",
            "none",
            "tree",
            "toggle",
            "rotate",
            "are",
            "Supply",
            "Capture",
            "Hash",
            "hash",
            "invert",
            "chrs",
            "slice",
            "minpairs",
            "maxpairs",
            "pairup",
            "collate",
            "flatmap",
            "deepmap",
            "duckmap",
            "nodemap",
        ] {
            assert!(seq_consumes(method), "Seq.{method} consumes");
        }
        for method in [
            "elems", "gist", "raku", "cache", "is-lazy", "WHAT", "Seq", "Map", "Str", "fmt", "end",
            "no-such",
        ] {
            assert!(!seq_consumes(method), "Seq.{method} does not consume");
        }
    }

    /// The methods that iterate a `Seq` with `pull-one` (the
    /// `seq_method_pulls_one` list the rows replaced), and some that reify it.
    #[test]
    fn seq_pulls_one_matrix() {
        for method in [
            "sum", "join", "min", "max", "minmax", "gist", "reduce", "classify", "Set", "SetHash",
            "Bag", "BagHash", "Mix", "MixHash", "Map", "Hash", "hash",
        ] {
            assert!(seq_pulls_one(method), "Seq.{method} iterates with pull-one");
        }
        for method in ["List", "elems", "sort", "Str", "no-such"] {
            assert!(!seq_pulls_one(method), "Seq.{method} reifies");
        }
    }

    /// The methods that answer a `Seq` from its type or identity, or only set
    /// a flag on it, and so never pull it (the list the rows replaced).
    #[test]
    fn seq_lazy_ok_matrix() {
        for method in [
            "WHICH", "WHERE", "defined", "DEFINITE", "isa", "does", "is-lazy", "cache", "Seq",
        ] {
            assert!(seq_lazy_ok(method), "Seq.{method} leaves the Seq unreified");
        }
        for method in ["elems", "gist", "List", "map", "Str", "no-such"] {
            assert!(!seq_lazy_ok(method), "Seq.{method} reifies or consumes");
        }
    }
}
