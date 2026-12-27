//! What introspection says about a built-in type's methods (ADR-14032).
//!
//! `.^can`, `.^find_method`/`.^lookup`, `.^methods` and the compile-time
//! `augment` conflict answer two questions about a built-in owner: does Rakudo
//! declare or list the method there, and does mutsu implement it. The first is
//! read from Rakudo itself: `rakudo_method_tables.txt`, the committed output of
//! `scripts/gen-rakudo-method-tables.raku`, which records per owner the keys
//! of `::(Owner).^method_table` (`declared`), the names `::(Owner).^methods`
//! lists (`methods`), the `declared` names that are `only` methods (`only`), and
//! the names language revision 6.e adds to each (`declared.e`, ...). The
//! second is the method table: a name is answered only where a row reaches
//! it. An owner the snapshot does not list (a role such as `Blob`, a class
//! mutsu models on its own) answers from its rows alone.
//!
//! The `augment` conflict reads the snapshot without the rows: Rakudo refuses
//! to redeclare a method it declares whether or not mutsu implements it.
//!
//! The snapshot is indexed on the first introspection call, never on the
//! startup path, and an owner's lists are parsed when that owner is first
//! asked about. It replaced the hand-kept recognition table
//! (`native_method_row_table.rs`), whose flags were baked from Rakudo once and
//! drifted from both Rakudo and the rows (#11271).

use super::method_snapshot_index_gen::OWNERS;
use crate::builtins::method_table::{owner_has_row, owner_row_names};
use crate::packed_strs::{PackedStrs, keys, packed_strs};
use crate::symbol_set::FewAsks;
use rustc_hash::FxHashSet;
use std::sync::OnceLock;

const SNAPSHOT: &str = mutsu_core::rakudo_data::METHOD_TABLES;

/// One list of the snapshot: its names in order, and the same as a set.
#[derive(Default)]
struct NameList {
    ordered: Vec<&'static str>,
    set: FxHashSet<&'static str>,
}

impl NameList {
    fn extend(&mut self, names: impl Iterator<Item = &'static str>) {
        for name in names {
            if self.set.insert(name) {
                self.ordered.push(name);
            }
        }
    }
}

/// An owner's lists: index 0 is the base revision's, index 1 the names 6.e
/// adds.
#[derive(Default)]
struct OwnerFacts {
    declared: [NameList; 2],
    methods: [NameList; 2],
    only: [NameList; 2],
}

/// Which list of an owner a question reads.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind {
    Declared,
    Methods,
    Only,
}

impl OwnerFacts {
    fn lists(&self, kind: Kind) -> &[NameList; 2] {
        match kind {
            Kind::Declared => &self.declared,
            Kind::Methods => &self.methods,
            Kind::Only => &self.only,
        }
    }

    /// Whether `name` is in the `kind` list of the program's revision.
    // Cost: O(1), at most two set probes and a thread-local read.
    fn has(&self, kind: Kind, name: &str) -> bool {
        let [base, e] = self.lists(kind);
        base.set.contains(name) || (e.set.contains(name) && revision_e())
    }

    /// The `kind` list of the program's revision, in snapshot order.
    // Cost: O(n), n = names of the list.
    fn names(&self, kind: Kind) -> Vec<&'static str> {
        let [base, e] = self.lists(kind);
        let mut names = base.ordered.clone();
        if revision_e() {
            names.extend(e.ordered.iter().filter(|name| !base.set.contains(*name)));
        }
        names
    }
}

/// Whether the program's language revision is 6.e.
// Cost: O(1), a thread-local read.
fn revision_e() -> bool {
    crate::parser::unit_revisions::revision_e_methods_visible()
}

/// The snapshot, by owner. Where each owner's lines are is a committed table
/// (`method_snapshot_index_gen.rs`, checked by the `method_snapshot_index` test),
/// so nothing scans the snapshot at startup; an owner's lists are parsed when
/// that owner is first asked about, so a program that introspects a few types
/// never pays for the other hundred (#14878).
struct Snapshot;

/// The owners of [`OWNERS`], in order.
static OWNER_NAMES: PackedStrs = packed_strs!(&keys(&OWNERS));

/// How many line ranges [`OWNERS`] lists in all.
const RANGE_COUNT: usize = {
    let (mut n, mut i) = (0, 0);
    while i < OWNERS.len() {
        n += OWNERS[i].1.len();
        i += 1;
    }
    n
};

/// Every owner's line ranges, owner after owner.
static RANGES: [(u32, u32); RANGE_COUNT] = {
    let mut out = [(0, 0); RANGE_COUNT];
    let (mut o, mut i) = (0, 0);
    while i < OWNERS.len() {
        let mut j = 0;
        while j < OWNERS[i].1.len() {
            out[o] = OWNERS[i].1[j];
            o += 1;
            j += 1;
        }
        i += 1;
    }
    out
};

/// The end of each owner's run in [`RANGES`].
static RANGE_ENDS: [u32; OWNERS.len()] = {
    let mut out = [0; OWNERS.len()];
    let (mut n, mut i) = (0, 0);
    while i < OWNERS.len() {
        n += OWNERS[i].1.len();
        out[i] = n as u32;
        i += 1;
    }
    out
};

/// One owner's parsed lists, by position in [`OWNERS`].
static OWNER_FACTS: [OnceLock<OwnerFacts>; OWNERS.len()] =
    [const { OnceLock::new() }; OWNERS.len()];

impl Snapshot {
    /// The facts of `owner`, or `None` when the snapshot does not list it.
    // Cost: O(log n) to find the owner, n = owners in the snapshot; the first call per
    // owner is O(l), l = bytes of that owner's lines.
    fn get(&self, owner: &str) -> Option<&OwnerFacts> {
        let at = OWNER_NAMES.binary_search(owner).ok()?;
        Some(OWNER_FACTS[at].get_or_init(|| parse_owner(owner_lines(at))))
    }

    /// Whether `name` is in the `kind` list of `owner` for the program's
    /// revision, or `None` when the snapshot does not list the owner.
    // Cost: O(log n) to find the owner, n = owners in the snapshot, plus O(1);
    // for the first few asks of a program O(l), l = bytes of the owner's
    // lines, which spares it the lists.
    fn has(&self, owner: &str, kind: Kind, name: &str) -> Option<bool> {
        static ASKS: FewAsks = FewAsks::new();
        let at = OWNER_NAMES.binary_search(owner).ok()?;
        if let Some(facts) = OWNER_FACTS[at].get() {
            return Some(facts.has(kind, name));
        }
        if !ASKS.still_few() {
            return self.get(owner).map(|facts| facts.has(kind, name));
        }
        let listed = |wanted: usize| {
            owner_lines(at)
                .filter_map(parse_line)
                .any(|(of, revision, mut names)| {
                    of == kind && revision == wanted && names.any(|listed| listed == name)
                })
        };
        Some(listed(0) || (listed(1) && revision_e()))
    }
}

/// The lines of the owner at `at` of [`OWNERS`].
// Cost: O(n) to iterate, n = its lines.
fn owner_lines(at: usize) -> impl Iterator<Item = &'static str> {
    let start = if at == 0 {
        0
    } else {
        RANGE_ENDS[at - 1] as usize
    };
    RANGES[start..RANGE_ENDS[at] as usize]
        .iter()
        .map(|&(start, end)| &SNAPSHOT[start as usize..end as usize])
}

/// A line's list, the revision it is for (0 the base, 1 what 6.e adds) and its
/// names.
// Cost: O(1), and O(l) to iterate, l = bytes of the line.
fn parse_line(line: &'static str) -> Option<(Kind, usize, impl Iterator<Item = &'static str>)> {
    let mut fields = line.split('\t');
    let (kind, _owner) = (fields.next()?, fields.next()?);
    let (kind, revision) = match kind.strip_suffix(".e") {
        Some(base) => (base, 1),
        None => (kind, 0),
    };
    let kind = match kind {
        "declared" => Kind::Declared,
        "methods" => Kind::Methods,
        "only" => Kind::Only,
        _ => return None,
    };
    Some((kind, revision, fields.filter(|name| !name.is_empty())))
}

/// The snapshot. Nothing is built: see [`Snapshot`].
// Cost: O(1).
fn facts() -> &'static Snapshot {
    &Snapshot
}

/// Parse one owner's lines into its lists.
// Cost: O(l), l = bytes of the lines.
fn parse_owner(lines: impl Iterator<Item = &'static str>) -> OwnerFacts {
    let mut entry = OwnerFacts::default();
    for (kind, revision, names) in lines.filter_map(parse_line) {
        let lists = match kind {
            Kind::Declared => &mut entry.declared,
            Kind::Methods => &mut entry.methods,
            Kind::Only => &mut entry.only,
        };
        lists[revision].extend(names);
    }
    entry
}

/// Whether a row reaches `name` from `owner`: a row of `owner` or of a class
/// in its MRO, and with `roles`, of a role one of them composes.
// Cost: O(m * r * k), m = MRO length, r = roles per class, k = rows named `name`.
fn row_reaches(owner: &str, name: &str, roles: bool) -> bool {
    if owner_has_row(owner, name) {
        return true;
    }
    let Some(mro) = crate::builtin_types::catalog::builtin_type_mro_strs(owner) else {
        return false;
    };
    mro.iter().any(|class| {
        owner_has_row(class, name)
            || (roles
                && crate::builtin_types::catalog::builtin_type_roles_strs(class)
                    .iter()
                    .any(|role| {
                        owner_has_row(role.split_once('[').map_or(role, |(base, _)| base), name)
                    }))
    })
}

/// Whether Rakudo declares `name` directly on the built-in `owner` (it is a
/// key of `::(owner).^method_table`) and a row of `owner` implements it; for
/// an owner the snapshot does not list, whether a row of `owner` does.
/// Documented model extensions retain their mutsu declaration separately.
/// `owner` is matched exactly, never folded: `.^can` asks once per MRO level.
// Cost: O(k), k = rows named `name`, plus two set probes.
pub(crate) fn native_method_declared(owner: &str, name: &str) -> bool {
    owner_has_row(owner, name)
        && (crate::builtins::method_table::rakuast_reflection::model_extension(owner, name)
            || facts().has(owner, Kind::Declared, name).unwrap_or(true))
}

/// Whether `owner` has the method `name` at all: declared there
/// ([`native_method_declared`]) or listed by its `.^methods` and reached by a
/// row (a method of a role it composes, `List.of`).
// Cost: as `row_reaches`.
pub(crate) fn native_method_row_exists(owner: &str, name: &str) -> bool {
    native_method_declared(owner, name)
        || (facts().has(owner, Kind::Methods, name) == Some(true) && row_reaches(owner, name, true))
}

/// Whether Rakudo's `owner` has `name` in its own method table, whether or not
/// a row of `owner` implements it (`Mu.Str`): the levels a `.WALK` finds.
// Cost: O(1), one set probe, or as [`native_method_row_exists`].
pub(crate) fn native_method_level(owner: &str, name: &str) -> bool {
    facts().has(owner, Kind::Declared, name) == Some(true) || native_method_row_exists(owner, name)
}

/// #10234: whether Rakudo declares `name` on `owner` as an `only` method,
/// which an `augment` of `owner` may not redeclare. Rakudo's fact alone.
// Cost: O(1), three set probes.
pub(crate) fn native_method_declared_only(owner: &str, name: &str) -> bool {
    [Kind::Declared, Kind::Only]
        .into_iter()
        .all(|kind| facts().has(owner, kind, name) == Some(true))
}

/// #10234: the compile-time error Rakudo raises when `augment class owner`
/// declares a method `name` that `owner` itself already declares. A plain,
/// `only` or `proto` method cannot be added next to any method of that name
/// in `owner`'s own method table, multi dispatcher or not (`augment class Str
/// { method uc {...} }` dies although `Str.uc` is a multi). A `multi`
/// candidate can join a multi, but not an `only` method. `None` when the
/// declaration is legal, including for a name `owner` only inherits
/// (`Array.sort`, declared on `List`). Rakudo's facts alone, whether or not
/// mutsu implements the method; an owner the snapshot does not list answers
/// from its rows.
// Cost: O(1) expected (set probes).
pub(crate) fn augment_core_method_conflict(
    owner: &str,
    name: &str,
    is_multi: bool,
) -> Option<String> {
    if is_multi {
        native_method_declared_only(owner, name).then(|| {
            format!(
                "Cannot have a multi candidate for '{name}' when an only method is also in the package '{owner}'"
            )
        })
    } else {
        let declared = facts()
            .has(owner, Kind::Declared, name)
            .unwrap_or_else(|| owner_has_row(owner, name));
        declared.then(|| {
            format!(
                "Package '{owner}' already has a method '{name}' (did you mean to declare a multi method?)"
            )
        })
    }
}

/// The names the snapshot says Rakudo declares directly on `owner` in the
/// base revision, in snapshot order and without duplicates; empty for an
/// owner the snapshot does not list. Only that owner's lines are parsed, on
/// its first question (see [`Snapshot`]).
// Cost: O(1) after the owner's first question; O(l) once, l = bytes of its lines.
pub(crate) fn snapshot_declared_base(owner: &str) -> &'static [&'static str] {
    facts()
        .get(owner)
        .map_or(&[], |facts| facts.declared[0].ordered.as_slice())
}

/// The names Rakudo declares directly on `owner` that a row of `owner` or of a
/// class in its MRO implements (`Map` declares `Bag`, mutsu's row is `Any`'s),
/// in snapshot order; for an owner the snapshot does not list, its rows'
/// names. `.^methods` lists these as the class's own method table.
// Cost: O(n * m * k), n = names declared, m = MRO length, k = rows per name.
pub(crate) fn declared_names_for_owner(owner: &str) -> Vec<&'static str> {
    match facts().get(owner) {
        Some(facts) => facts
            .names(Kind::Declared)
            .into_iter()
            .filter(|name| row_reaches(owner, name, false))
            .collect(),
        None => owner_row_names(owner),
    }
}

/// The names `::(owner).^methods(:local)` lists for a class of the snapshot
/// that mutsu's catalog does not model: the declared ones a row reaches, and
/// `POPULATE`, which composing gives every class. Empty for any other owner.
// Cost: as [`declared_names_for_owner`].
pub(crate) fn own_names_for_owner(owner: &str) -> Vec<&'static str> {
    if owner.starts_with("CX::") && facts().get(owner).is_none() {
        // The control exceptions declare their message and nothing else.
        return vec!["message", "POPULATE"];
    }
    if facts().get(owner).is_none() {
        return Vec::new();
    }
    let mut names = declared_names_for_owner(owner);
    if !names.contains(&"POPULATE") {
        names.push("POPULATE");
    }
    names
}

/// The `.^methods` names of a built-in `owner` (already run through
/// `canonical_builtin_owner`): the names Rakudo's `.^methods` lists that a row
/// of the owner or of a class in its MRO answers, in snapshot order; for an
/// owner the snapshot does not list, its rows' names. A composed role's own
/// methods are listed by the caller, with the role as their package.
// Cost: O(n * m * r * k) (see `row_reaches`), n = names listed.
pub(crate) fn introspectable_names_for_owner(owner: &str) -> Vec<&'static str> {
    match facts().get(owner) {
        Some(facts) => facts
            .names(Kind::Methods)
            .into_iter()
            .filter(|name| row_reaches(owner, name, false))
            .collect(),
        None => owner_row_names(owner),
    }
}

/// Whether `name` is in [`introspectable_names_for_owner`]`(owner)`, without
/// building the list.
// Cost: as `row_reaches`.
pub(crate) fn introspectable_name_listed(owner: &str, name: &str) -> bool {
    match facts().has(owner, Kind::Methods, name) {
        Some(listed) => listed && row_reaches(owner, name, false),
        None => owner_has_row(owner, name),
    }
}

/// Whether language revision 6.e adds `name` to `owner`'s method table: the
/// `declared.e` names a `REVISION_E` method row is checked against.
#[cfg(test)]
pub(crate) fn declared_in_revision_e(owner: &str, name: &str) -> bool {
    facts()
        .get(owner)
        .is_some_and(|facts| facts.declared[1].set.contains(name))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_snapshot_parses() {
        assert!(facts().get("Rat").unwrap().has(Kind::Declared, "numerator"));
        assert!(facts().get("Int").unwrap().has(Kind::Methods, "FatRat"));
        assert!(facts().get("Str").unwrap().has(Kind::Only, "Int"));
        assert!(!facts().get("Str").unwrap().has(Kind::Only, "uc"));
    }

    #[test]
    fn the_lines_and_the_lists_agree() {
        for owner in ["Rat", "Str", "Any"] {
            for kind in [Kind::Declared, Kind::Methods, Kind::Only] {
                for name in ["numerator", "Int", "uc", "FatRat", ""] {
                    let read = facts().has(owner, kind, name);
                    assert_eq!(read, Some(facts().get(owner).unwrap().has(kind, name)));
                }
            }
        }
        assert_eq!(facts().has("NoSuchOwner", Kind::Methods, "x"), None);
    }

    #[test]
    fn a_declared_method_needs_a_row() {
        assert!(native_method_declared("Str", "chars"));
        assert!(native_method_declared("Rat", "numerator"));
        assert!(!native_method_declared("NoSuchOwner", "no-such-method"));
        // Rakudo declares it, but mutsu has no row for it.
        assert!(!native_method_declared("Any", "iterator-and-first"));
    }

    #[test]
    fn the_augment_conflict_is_rakudo_s() {
        assert!(augment_core_method_conflict("Str", "uc", false).is_some());
        assert!(augment_core_method_conflict("Str", "Int", true).is_some());
        assert!(augment_core_method_conflict("Str", "uc", true).is_none());
        // Inherited, not declared.
        assert!(augment_core_method_conflict("Array", "sort", false).is_none());
        // Declared by Rakudo, whether or not mutsu implements it.
        assert!(augment_core_method_conflict("Any", "iterator-and-first", false).is_some());
    }

    #[test]
    fn introspection_lists_only_what_a_row_reaches() {
        let int = introspectable_names_for_owner("Int");
        assert!(int.contains(&"FatRat"));
        assert!(int.iter().all(|name| row_reaches("Int", name, false)));
    }
}

#[cfg(test)]
mod method_snapshot_index {
    use super::*;

    /// The committed owner index matches a fresh scan of the snapshot; when it
    /// fails, run `python3 -I scripts/gen-method-snapshot-index.py`.
    #[test]
    fn committed_index_matches_the_snapshot() {
        let mut scanned: std::collections::BTreeMap<&str, Vec<(u32, u32)>> = Default::default();
        let mut pos = 0usize;
        for line in SNAPSHOT.split('\n') {
            let end = pos + line.len();
            if !line.starts_with('#') {
                let mut fields = line.splitn(3, '\t');
                if let (Some(_), Some(owner)) = (fields.next(), fields.next()) {
                    scanned
                        .entry(owner)
                        .or_default()
                        .push((pos as u32, end as u32));
                }
            }
            pos = end + 1;
        }
        let committed: Vec<(&str, Vec<(u32, u32)>)> =
            OWNERS.iter().map(|(o, r)| (*o, r.to_vec())).collect();
        let fresh: Vec<(&str, Vec<(u32, u32)>)> = scanned.into_iter().collect();
        assert!(committed == fresh, "method_snapshot_index_gen.rs is stale");
        assert!(
            OWNERS
                .windows(2)
                .all(|w| w[0].0.as_bytes() < w[1].0.as_bytes())
        );
    }
}
