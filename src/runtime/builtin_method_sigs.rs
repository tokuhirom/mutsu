//! The candidate signatures of rakudo's multi methods on core types, for the
//! candidate list of an `X::Multi::NoMatch` raised by a built-in method
//! ("Cannot resolve caller skip(Seq:D: Int:D, Int:D, Int:D); none of these
//! signatures matches:" followed by one line per candidate).
//!
//! Built-in methods are rows of the method table, not user-visible
//! `Signature`s, so the lists come from `builtin_method_sigs.tsv`, which
//! `scripts/builtin-method-sigs.raku` reads off rakudo's own multi
//! dispatchers (the same approach as `rakuast/ctor_names.tsv`).

use rustc_hash::FxHashMap;
use std::sync::OnceLock;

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

type Methods = FxHashMap<&'static str, Entry>;

/// The rows of one type: contiguous in the file, and read into entries the
/// first time the type is asked for. A program asks for a few of the types.
struct Section {
    rows: &'static str,
    methods: OnceLock<Methods>,
}

static TSV: &str = mutsu_core::rakudo_data::METHOD_SIGS;

/// Where each type's rows are.
// Cost: O(r), r = rows of the table, once per process.
fn sections() -> &'static FxHashMap<&'static str, Section> {
    static SECTIONS: OnceLock<FxHashMap<&'static str, Section>> = OnceLock::new();
    SECTIONS.get_or_init(|| {
        let mut sections = FxHashMap::default();
        let mut rest = TSV;
        while let Some((ty, _)) = rest.split_once('\t') {
            let mut end = 0;
            while rest[end..].strip_prefix(ty).is_some_and(|row| row.starts_with('\t')) {
                end = rest[end..].find('\n').map_or(rest.len(), |at| end + at + 1);
            }
            let (rows, later) = rest.split_at(end);
            let methods = OnceLock::new();
            sections.insert(ty, Section { rows, methods });
            rest = later;
        }
        sections
    })
}

/// What the type `ty` itself declares; `None` for a type outside the table.
// Cost: O(1), plus O(r) once per type, r = its rows.
fn methods_of(ty: &str) -> Option<&'static Methods> {
    let section = sections().get(ty)?;
    Some(section.methods.get_or_init(|| read_rows(section.rows)))
}

// Cost: O(r), r = bytes of `rows`.
fn read_rows(rows: &'static str) -> Methods {
    let mut methods = Methods::default();
    for line in rows.lines() {
        let mut parts = line.splitn(3, '\t').skip(1);
        let (Some(method), Some(sig)) = (parts.next(), parts.next()) else {
            continue;
        };
        let entry: &mut Entry = methods.entry(method).or_default();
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
    methods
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
        .find_map(|ty| methods_of(ty)?.get(method).filter(|entry| holds(entry)))
}

/// The facts of the method object of `method` that the core type `type_name`
/// itself holds. `None` for a method the type inherits or rakudo lacks, for a
/// type outside the core catalog, and for the methods rakudo writes in NQP,
/// which have no signature.
// Cost: O(1), two hash probes.
pub(crate) fn method_facts(type_name: &str, method: &str) -> Option<MethodFacts> {
    methods_of(type_name)?.get(method)?.object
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
    methods_of(type_name)
        .and_then(|methods| methods.get(method))
        .is_some_and(|entry| !entry.only)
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
    methods_of(type_name)
        .and_then(|methods| methods.get(method))
        .is_some_and(|entry| entry.only)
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
        let unread: Vec<&str> = super::sections()
            .keys()
            .filter_map(|ty| super::methods_of(ty))
            .flat_map(|methods| methods.values())
            .filter_map(|entry| entry.object.as_ref())
            .map(|MethodFacts { signature, .. }| *signature)
            .filter(|signature| super::signature_params(signature).is_none())
            .collect();
        assert!(unread.is_empty(), "{unread:#?}");
    }

    #[test]
    fn every_row_is_in_the_section_of_its_type() {
        let rows: usize = super::sections().values().map(|s| s.rows.lines().count()).sum();
        assert_eq!(rows, super::TSV.lines().count());
    }

    #[test]
    fn an_unknown_method_has_no_list() {
        assert!(candidate_signatures("Str", "no-such-method").is_none());
    }
}
