//! The candidate signatures of rakudo's multi methods on core types, for the
//! candidate list of an `X::Multi::NoMatch` raised by a built-in method
//! ("Cannot resolve caller skip(Seq:D: Int:D, Int:D, Int:D); none of these
//! signatures matches:" followed by one line per candidate).
//!
//! Built-in methods are rows of the method table, not user-visible
//! `Signature`s, so the lists come from `builtin_method_sigs.tsv`, which
//! `scripts/builtin-method-sigs.raku` reads off rakudo's own multi
//! dispatchers (the same approach as `rakuast/ctor_names.tsv`).

use crate::symbol::Symbol;
use rustc_hash::FxHashMap;
use std::sync::{OnceLock, PoisonError, RwLock};

/// What a core type declares under one method name.
#[derive(Default)]
struct Entry {
    /// An only method (a `-` row): its bind failure is not a NoMatch.
    only: bool,
    /// The proto's positional bounds, invocant included (a `#<arity>-<count>`
    /// row), when it does not take every positional (`proto method chars(*%)`).
    proto_positionals: Option<(usize, usize)>,
    /// The candidates' signatures, in dispatch order.
    sigs: Vec<&'static str>,
    /// What the type's method object says of itself (an `=` or `~` row).
    object: Option<MethodFacts>,
}

/// What rakudo's `Type.^lookup("method")` says about itself.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct MethodFacts {
    /// The type that declares the method: `Cool` for `Str.uc`.
    pub(crate) package: &'static str,
    /// Its signature's gist: `(Cool $:: *%)`.
    pub(crate) signature: &'static str,
    /// Whether it is an `only` method, not the dispatcher of a multi.
    pub(crate) only: bool,
}

static TSV: &str = mutsu_core::rakudo_data::METHOD_SIGS;

/// The entries asked for so far: `None` for a pair the table does not list.
type Memo = FxHashMap<(Symbol, Symbol), Option<&'static Entry>>;

/// How many pairs [`entry_of`] remembers before it stops adding absent ones: a
/// program can ask about any number of names it makes up.
const MEMO_LIMIT: usize = 8192;

/// What the type `ty` itself declares under the name `method`; `None` for a
/// type or a method outside the table.
// Cost: O(1), plus O(log r + e) once per pair of names, r = rows of the table,
// e = bytes of the pair's rows; past `MEMO_LIMIT` pairs, O(log r) for each
// question about an absent one.
fn entry_of(ty: &str, method: &str) -> Option<&'static Entry> {
    static MEMO: OnceLock<RwLock<Memo>> = OnceLock::new();
    let memo = MEMO.get_or_init(Default::default);
    let known_names = Symbol::lookup(ty).zip(Symbol::lookup(method));
    if let Some(key) = known_names
        && let Some(known) = memo.read().unwrap_or_else(PoisonError::into_inner).get(&key)
    {
        return *known;
    }
    let rows = rows_of(ty, method);
    let mut memo = memo.write().unwrap_or_else(PoisonError::into_inner);
    if rows.is_empty() {
        if let Some(key) = known_names
            && memo.len() < MEMO_LIMIT
        {
            memo.insert(key, None);
        }
        return None;
    }
    // Leaked once per pair the table lists, so at most a few thousand times.
    *memo
        .entry((Symbol::intern(ty), Symbol::intern(method)))
        .or_insert_with(|| Some(Box::leak(Box::new(read_rows(rows)))))
}

/// The rows of `method` on `ty`, found by halving the sorted table: a program
/// that asks about a few methods reads a few of its lines, not all 445 kB.
// Cost: O(log r + e), r = rows of the table, e = bytes of the rows found.
fn rows_of(ty: &str, method: &str) -> &'static str {
    let key_at = |at: usize| {
        let mut fields = TSV[at..].splitn(3, '\t');
        (fields.next().unwrap_or_default(), fields.next().unwrap_or_default())
    };
    let next_line = |at: usize| {
        let rest = &TSV.as_bytes()[at..];
        rest.iter().position(|&b| b == b'\n').map_or(TSV.len(), |n| at + n + 1)
    };
    // Every row before `low` sorts before the pair, none from `high` on does;
    // both are starts of lines.
    let (mut low, mut high) = (0, TSV.len());
    while low < high {
        let middle = low + (high - low) / 2;
        let line = TSV.as_bytes()[low..middle]
            .iter()
            .rposition(|&b| b == b'\n')
            .map_or(low, |n| low + n + 1);
        if key_at(line) < (ty, method) {
            low = next_line(line);
        } else {
            high = line;
        }
    }
    let mut end = low;
    while end < TSV.len() && key_at(end) == (ty, method) {
        end = next_line(end);
    }
    &TSV[low..end]
}

// Cost: O(r), r = bytes of `rows`, the rows of one method.
fn read_rows(rows: &'static str) -> Entry {
    let mut entry = Entry::default();
    for sig in rows.lines().filter_map(|line| line.splitn(3, '\t').nth(2)) {
        if let Some(object) = sig.strip_prefix(['=', '~']) {
            entry.object = object.split_once(' ').map(|(package, signature)| MethodFacts {
                package,
                signature,
                only: sig.starts_with('~'),
            });
        } else if sig == "-" {
            entry.only = true;
        } else if let Some(bounds) = sig.strip_prefix('#') {
            entry.proto_positionals = bounds
                .split_once('-')
                .and_then(|(lo, hi)| Some((lo.parse().ok()?, hi.parse().ok()?)));
        } else {
            entry.sigs.push(sig);
        }
    }
    entry
}

/// The entry of the first type in `type_name`'s ancestry (itself, then up to
/// `Any`/`Mu`) that declares `method`.
// Cost: O(a) hash probes, a = the ancestry length of `type_name`.
fn lookup(type_name: &str, method: &str) -> Option<&'static Entry> {
    find(type_name, method, |entry| entry.only || !entry.sigs.is_empty())
}

/// The first entry of `method` in `type_name`'s ancestry that `holds` accepts.
// Cost: O(a) hash probes, a = the ancestry length of `type_name`.
fn find(
    type_name: &str,
    method: &str,
    holds: impl Fn(&Entry) -> bool,
) -> Option<&'static Entry> {
    let own = [type_name];
    let chain = crate::builtin_types::ancestry::builtin_type_narrowness_chain(type_name)
        .unwrap_or(&own[..]);
    chain
        .iter()
        .chain(["Any", "Mu"].iter())
        .find_map(|ty| entry_of(ty, method).filter(|entry| holds(entry)))
}

/// The facts of the method object of `method` that the core type `type_name`
/// itself holds. `None` for a method the type inherits or rakudo lacks, for a
/// type outside the core catalog, and for the methods rakudo writes in NQP,
/// which have no signature.
// Cost: O(1), two hash probes.
pub(crate) fn method_facts(type_name: &str, method: &str) -> Option<MethodFacts> {
    entry_of(type_name, method)?.object
}

/// [`method_facts`] of the first type in `type_name`'s ancestry that declares
/// `method`.
// Cost: O(a) hash probes, a = the ancestry length of `type_name`.
pub(crate) fn inherited_method_facts(type_name: &str, method: &str) -> Option<MethodFacts> {
    find(type_name, method, |entry| entry.object.is_some())?.object
}

/// Whether `type_name` itself (no ancestor) declares `method` as a multi:
/// `declares_multi_locally("Mu", "print")`.
// Cost: O(1), two hash probes.
pub(crate) fn declares_multi_locally(type_name: &str, method: &str) -> bool {
    entry_of(type_name, method).is_some_and(|entry| !entry.only)
}

/// Whether rakudo's core type `type_name` (or an ancestor up to `Any`/`Mu`)
/// declares `method`, as an only method or a multi.
// Cost: O(a) hash probes, a = the ancestry length of `type_name`.
pub(crate) fn declares(type_name: &str, method: &str) -> bool {
    lookup(type_name, method).is_some()
}

/// Whether `type_name` itself (no ancestor) declares `method` as an only
/// method.
// Cost: O(1), two hash probes.
pub(crate) fn declares_only_locally(type_name: &str, method: &str) -> bool {
    entry_of(type_name, method).is_some_and(|entry| entry.only)
}

/// The candidate signatures `method` has on the core type `type_name`: the
/// list of the first type in its ancestry that declares the method. `None`
/// when that type declares it as an only method (its bind failure is not a
/// `X::Multi::NoMatch`), or when no listed type declares it (a type outside
/// the core catalog).
// Cost: O(a) hash probes, a = the ancestry length of `type_name`.
pub(crate) fn candidate_signatures(type_name: &str, method: &str) -> Option<&'static [&'static str]> {
    lookup(type_name, method)
        .filter(|entry| !entry.only)
        .map(|entry| entry.sigs.as_slice())
}

/// The candidate list of a `X::Multi::NoMatch` message for `method` on
/// `type_name`: one `\n    <signature>` line per candidate, empty when the
/// table lists none.
// Cost: O(a + c), a = the ancestry length of `type_name`, c = candidates.
pub(crate) fn candidate_lines(type_name: &str, method: &str) -> String {
    candidate_signatures(type_name, method)
        .map(|sigs| sigs.iter().map(|sig| format!("\n    {sig}")).collect())
        .unwrap_or_default()
}

/// The positional bounds (required, maximum; invocant included) of the proto
/// a multi `method` on `type_name` binds first, when it is bounded: a call
/// with more positionals fails the proto's bind ("Too many positionals
/// passed") rather than raising `X::Multi::NoMatch`.
// Cost: O(a) hash probes, a = the ancestry length of `type_name`.
pub(crate) fn proto_positional_bounds(type_name: &str, method: &str) -> Option<(usize, usize)> {
    lookup(type_name, method)
        .filter(|entry| !entry.only)
        .and_then(|entry| entry.proto_positionals)
}

/// The parameters and the return type a signature gist of the table stands
/// for. The gist writes the invocant (`$`, `\SELF`) with two colons; the parser
/// wants one, and the closing parenthesis after a `*%_`.
// Cost: the parse of the parameter list.
pub(crate) fn signature_params(gist: &str) -> Option<(Vec<crate::ast::ParamDef>, Option<String>)> {
    let list = gist.strip_prefix('(')?.strip_suffix(')')?;
    // `Cool.subst-mutate`'s invocant has a trait, which follows the colon.
    let list = list.replacen(": is rw:", " is rw:", 1);
    let source = match list.split_once(":: ") {
        Some((before, after)) if !before.contains(',') => format!("{before}: {after})"),
        _ => format!("{list})"),
    };
    let (rest, params, returns) = crate::parser::parse_slang_signature(&source)?;
    (rest.trim_start() == ")").then_some((params, returns))
}

#[cfg(test)]
mod tests {
    use super::{MethodFacts, candidate_signatures};

    #[test]
    fn a_method_declared_on_any_is_found_from_a_subtype() {
        let sigs = candidate_signatures("Seq", "skip").expect("Any.skip is a multi");
        assert_eq!(sigs.len(), 4);
        assert_eq!(sigs[0], "($:: *%_)");
    }

    #[test]
    fn a_str_method_lists_cool_and_str_candidates() {
        let sigs = candidate_signatures("Str", "lines").expect("Str.lines is a multi");
        assert_eq!(sigs.len(), 8);
        assert!(sigs[0].starts_with("(Cool:D"));
    }

    #[test]
    fn a_one_candidate_multi_is_listed() {
        let sigs = candidate_signatures("Any", "Array").expect("Any.Array is a multi");
        assert_eq!(sigs, ["($:: *%_)"]);
    }

    #[test]
    fn an_only_method_hides_an_ancestor_multi() {
        // `List.eager` is an only method; `Any.eager` is a multi.
        assert!(candidate_signatures("Any", "eager").is_some());
        assert!(candidate_signatures("List", "eager").is_none());
    }

    #[test]
    fn a_bounded_proto_is_recorded() {
        // `proto method chars(*%)` binds the invocant only.
        assert_eq!(super::proto_positional_bounds("Str", "chars"), Some((1, 1)));
        assert_eq!(super::proto_positional_bounds("Str", "lines"), None);
    }

    #[test]
    fn a_local_multi_ignores_the_ancestry() {
        assert!(super::declares_multi_locally("Mu", "print"));
        // `head` and `STORE` are `Any`'s, not `Mu`'s.
        assert!(!super::declares_multi_locally("Mu", "head"));
        assert!(!super::declares_multi_locally("Mu", "STORE"));
    }

    #[test]
    fn a_method_object_names_its_declaring_type() {
        let uc = super::method_facts("Str", "uc").expect("Str.uc");
        assert_eq!((uc.package, uc.signature, uc.only), ("Cool", "(Cool $:: *%)", false));
        let abs = super::method_facts("Int", "abs").expect("Int.abs");
        assert_eq!((abs.package, abs.signature, abs.only), ("Int", "(Int:D $:: *%_ --> Int:D)", true));
        assert!(super::method_facts("Str", "no-such-method").is_none());
    }

    #[test]
    fn every_method_signature_is_read() {
        let unread: Vec<&str> = keys()
            .into_iter()
            .filter_map(|(ty, method)| super::entry_of(ty, method)?.object.as_ref())
            .map(|MethodFacts { signature, .. }| *signature)
            .filter(|signature| super::signature_params(signature).is_none())
            .collect();
        assert!(unread.is_empty(), "{unread:#?}");
    }

    /// The type and method of each row, in the table's order.
    fn keys() -> Vec<(&'static str, &'static str)> {
        super::TSV
            .lines()
            .map(|row| {
                let mut fields = row.split('\t');
                (fields.next().expect("type"), fields.next().expect("method"))
            })
            .collect()
    }

    #[test]
    fn the_table_is_sorted_and_every_row_is_found() {
        let mut keys = keys();
        let rows = keys.len();
        assert!(keys.is_sorted(), "rows_of halves the table by type and method");
        keys.dedup();
        let found = keys.iter().map(|(ty, method)| super::rows_of(ty, method).lines().count());
        assert_eq!(found.sum::<usize>(), rows);
        for (ty, method) in [("", ""), ("Any", ""), ("Any", "zzz"), ("Zzz", "new"), ("An", "abs")] {
            assert_eq!(super::rows_of(ty, method), "", "{ty}.{method}");
        }
    }

    #[test]
    fn an_unknown_method_has_no_list() {
        assert!(candidate_signatures("Str", "no-such-method").is_none());
    }
}
