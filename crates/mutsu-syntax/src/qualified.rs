//! Package-qualified names, classified and built once per pair.
//!
//! # Why this module exists
//!
//! A package-qualified name is a *derived* name: `Pkg::thing` is a function of
//! the package and the thing, both of which the caller already holds. The
//! obvious way to get one is `format!("{pkg}::{name}")`, and the obvious way to
//! ask whether a name is qualified at all is `name.contains("::")`. Both do at
//! run time what the source text decided once.
//!
//! That is the same finding [`crate::meta_ns`] records for
//! `__mutsu_*` metadata keys, in a different namespace, and it is measurably
//! larger. Profiling one `JSON::Fast` decode (issue
//! [#8898](https://github.com/tokuhirom/mutsu/issues/8898)):
//!
//! | | inclusive share of one decode |
//! |---|---:|
//! | `resolve_type_in_current_package` | 5.11% (0.48% of the program in `format!` alone) |
//! | `running_module_bareword` | 1.54% (+0.77% `format!`) |
//! | `set_our_var` | 1.23% |
//! | `resolve_type_name_for_owner` | 1.16% (+0.45% `format!`) |
//!
//! `<core::str::pattern::StrSearcher>::new` — the `"::"` searches — was
//! constructed 1,390,603 times in a ten-decode run, and its top callers are
//! exactly those functions. `Symbol::intern` is 4.34% inclusive, largely
//! re-interning names that were just built.
//!
//! # What it does
//!
//! Symbols are global and append-only: an id, once assigned to a string, is
//! never reused or remapped. So every question below has one answer for the
//! life of the process, and every one of them is memoized per thread:
//!
//! - [`qualified`] builds `Pkg::name` once per `(package, name)` pair.
//! - [`package_parent`] strips one trailing `::` segment, once per package.
//! - [`package_ancestors`] walks that chain without allocating, which is the
//!   shape every "try this name in each enclosing package" loop wants.
//! - [`is_qualified`], [`is_routine_scoped_package`] and [`is_global_package`]
//!   classify a name once.
//! - [`unqualified_part`] strips a qualifier back off, once per name.
//!
//! # The gate
//!
//! `scripts/check-name-scans.sh` is a shrinking ratchet over the call sites
//! that still do this by hand, modelled on `scripts/check-magic-keys.sh` and
//! for the same reason: the memoized helpers existing is not enough, because
//! nothing stops the next site being written. `src/parser/` and
//! `src/compiler/` are exempt — deciding what a name *is* from its text is
//! precisely their job, and doing it there is the point.

use crate::symbol::{Symbol, wk};

mod split;
mod var;
pub use split::{
    ends_with_segments, has_separator, is_inside_package, is_type_capture, last_segment,
    last_separator, segments, separators, split_first, split_qualified, stash_stem, text_segments,
    type_capture_name,
};
pub use var::{QualifiedVar, qualified_var, qualified_var_package, split_qualified_var};

/// `<pkg>::<name>` as an interned `Symbol`, built once per pair.
///
/// Use [`Symbol::as_str`] on the result for the `&str`-keyed APIs; it hands
/// back the interner's own `&'static str` and allocates nothing.
pub fn qualified(pkg: Symbol, name: Symbol) -> Symbol {
    thread_local! {
        static PAIRS: std::cell::RefCell<rustc_hash::FxHashMap<(Symbol, Symbol), Symbol>> =
            std::cell::RefCell::new(rustc_hash::FxHashMap::default());
    }
    let pair = (pkg, name);
    if let Some(sym) = PAIRS.with(|c| c.borrow().get(&pair).copied()) {
        return sym;
    }
    let sym = Symbol::intern(&format!("{}::{}", pkg.as_str(), name.as_str()));
    PAIRS.with(|c| {
        c.borrow_mut().insert(pair, sym);
    });
    sym
}

/// `<owner>\0<attr>` as an interned `Symbol`, built once per pair: the key an
/// instance stores a private attribute under when it is qualified by its
/// declaring class (so a subclass's same-named `$!x` is a distinct slot).
// Cost: O(1) amortized (one memo probe; the first call per pair interns).
pub fn qualified_attr_key(owner: Symbol, attr: Symbol) -> Symbol {
    thread_local! {
        static PAIRS: std::cell::RefCell<rustc_hash::FxHashMap<(Symbol, Symbol), Symbol>> =
            std::cell::RefCell::new(rustc_hash::FxHashMap::default());
    }
    let pair = (owner, attr);
    if let Some(sym) = PAIRS.with(|c| c.borrow().get(&pair).copied()) {
        return sym;
    }
    let sym = Symbol::intern(&format!("{}\0{}", owner.as_str(), attr.as_str()));
    PAIRS.with(|c| {
        c.borrow_mut().insert(pair, sym);
    });
    sym
}

/// The six variable names an attribute is read under inside a method —
/// `!x`, `.x`, `@!x`, `@.x`, `%!x`, `%.x` — as interned `Symbol`s, built once
/// per attribute.
// Cost: O(1) amortized (one memo probe; the first call per attribute interns).
pub fn attr_twigil_names(attr: Symbol) -> [Symbol; 6] {
    thread_local! {
        static NAMES: std::cell::RefCell<rustc_hash::FxHashMap<Symbol, [Symbol; 6]>> =
            std::cell::RefCell::new(rustc_hash::FxHashMap::default());
    }
    if let Some(names) = NAMES.with(|c| c.borrow().get(&attr).copied()) {
        return names;
    }
    let bare = attr.as_str();
    let names = ["!", ".", "@!", "@.", "%!", "%."].map(|t| Symbol::intern(&format!("{t}{bare}")));
    NAMES.with(|c| {
        c.borrow_mut().insert(attr, names);
    });
    names
}

/// `pkg` with its last `::` segment removed, or `None` when it has only one.
///
/// This is `rsplit_once("::")` decided once per package rather than per walk
/// step: a type lookup walks the whole enclosing chain, and every lookup for
/// the same package walks the same chain.
// Cost: O(1) on a hit (one atomic load from a symbol-indexed table); the
// first call per symbol scans and interns.
pub fn package_parent(pkg: Symbol) -> Option<Symbol> {
    // A pure function of the text, so a process-global table indexed by
    // symbol id answers it: no thread-local, no hash, no `RefCell` borrow.
    static PARENTS: crate::symbol::SymbolSymMemo = crate::symbol::SymbolSymMemo::new();
    PARENTS.get_opt(pkg, |text| {
        split::last_separator(text).map(|at| Symbol::intern(&text[..at]))
    })
}

/// `pkg` and each enclosing package in turn: `Foo::Bar::Baz`, `Foo::Bar`,
/// `Foo`. Every step is a memo hit, and the walk allocates nothing.
///
/// The empty package yields nothing, so a loop over this is already the
/// `while !pkg.is_empty()` the hand-written walks open with.
pub fn package_ancestors(pkg: Symbol) -> PackageAncestors {
    PackageAncestors { next: Some(pkg) }
}

/// The last package [`package_ancestors`] yields: `Foo` for `Foo::Bar::Baz`,
/// `Foo` itself for `Foo`. `None` for the empty name.
// Cost: O(1) on a memo hit; O(d) once per symbol, d = nesting depth.
pub fn outermost_package(pkg: Symbol) -> Option<Symbol> {
    static OUTERMOST: crate::symbol::SymbolSymMemo = crate::symbol::SymbolSymMemo::new();
    OUTERMOST.get_opt(pkg, |text| package_ancestors(Symbol::intern(text)).last())
}

/// The iterator [`package_ancestors`] answers.
pub struct PackageAncestors {
    next: Option<Symbol>,
}

impl Iterator for PackageAncestors {
    type Item = Symbol;

    fn next(&mut self) -> Option<Symbol> {
        let cur = self.next?;
        if cur.as_str().is_empty() {
            self.next = None;
            return None;
        }
        self.next = package_parent(cur);
        Some(cur)
    }
}

/// Everything a symbol's TEXT decides, classified on first ask and kept in a
/// flag table indexed by symbol id.
///
/// A table rather than a map because ids are dense and assigned in order: a
/// `Vec` push in the worst case, a bounds-checked byte read otherwise.
mod flags {
    use crate::symbol::Symbol;

    pub(super) const CLASSIFIED: u8 = 1 << 0;
    /// The name carries a `::` qualifier.
    pub(super) const QUALIFIED: u8 = 1 << 1;
    /// The "package" is a routine-scope mangled name (`Pkg::&sub/arity`),
    /// which is not a package name at all and must not be walked as one.
    pub(super) const ROUTINE_SCOPED: u8 = 1 << 2;
    /// An `@` variable addressed through a real package stash.
    pub(super) const PACKAGE_ARRAY: u8 = 1 << 3;
    /// A `%` variable addressed through a real package stash.
    pub(super) const PACKAGE_HASH: u8 = 1 << 4;

    // Cost: O(1) on a hit (one atomic load from a symbol-indexed table).
    #[inline]
    pub fn of(sym: Symbol) -> u8 {
        // Process-global and lock-free: the classification is a pure function
        // of the text, so one table serves every thread, and a hit is one
        // atomic load where the thread-local `RefCell<Vec<u8>>` it replaces
        // paid a thread-local access and a borrow-flag write pair.
        static TABLE: crate::symbol::SymbolMemo = crate::symbol::SymbolMemo::new();
        TABLE.get(sym, |text| u16::from(classify(text))) as u8
    }

    fn classify(text: &str) -> u8 {
        let mut f = CLASSIFIED;
        if super::split::has_separator(text) {
            f |= QUALIFIED;
        }
        match text.split_at_checked(1) {
            Some(("@", rest)) if names_package_stash(rest) => f |= PACKAGE_ARRAY,
            Some(("%", rest)) if names_package_stash(rest) => f |= PACKAGE_HASH,
            _ => {}
        }
        if crate::str_scan::has_routine_scope_marker(text) {
            f |= ROUTINE_SCOPED;
        }
        f
    }

    /// Whether a sigil-stripped `Pkg::name` addresses a real package stash,
    /// not a lexical pseudo-stash (`MY::`, `OUTER::`, `CALLER::`, ...) or the
    /// compiler's internal spelling of one (`@__mutsu_outer::0:a`, the
    /// resolved slot of an `@OUTER::a` past a shadowing `my @a`).
    fn names_package_stash(rest: &str) -> bool {
        let Some(at) = super::split::separators(rest).next() else {
            return false;
        };
        let (head, tail) = (&rest[..at], &rest[at + 2..]);
        if head.starts_with("__mutsu") {
            return false;
        }
        super::split::has_separator(tail)
            || !matches!(
                head,
                "SETTING"
                    | "CALLER"
                    | "CALLERS"
                    | "OUTER"
                    | "OUTERS"
                    | "CORE"
                    | "MY"
                    | "DYNAMIC"
                    | "UNIT"
                    | "LEXICAL"
                    | "CLIENT"
            )
    }
}

/// Whether `name` carries a `::` qualifier, decided once per symbol.
// Inlined: every routine-frame push asks, and the call itself cost more than
// the memo load it wraps.
#[inline]
pub fn is_qualified(name: Symbol) -> bool {
    flags::of(name) & flags::QUALIFIED != 0
}

/// [`is_qualified`] for a caller that holds only the name's text.
///
/// Answered from the text itself: the flag [`is_qualified`] memoizes is
/// exactly [`split::has_separator`], and a byte scan of a short name is
/// cheaper than the intern-table lookup (a thread-local hash probe plus a
/// string compare) that finding the symbol would cost. It interns nothing.
// Cost: O(|name|), one `memchr` pass when the name has no `:`.
pub fn is_qualified_str(name: &str) -> bool {
    split::has_separator(name)
}

/// Whether `key`, a key of a package's stash, is no spelling of a symbol: its
/// name holds a `::` or starts with a second sigil (`$x::y`, `$$`). The stash
/// keeps such an entry under the key as written, where `$Pkg::x::y` does not
/// find it. A routine's or operator's key is always a symbol's.
// Cost: O(|key|).
pub fn is_literal_stash_key(key: &str) -> bool {
    match key.as_bytes().first() {
        Some(b'$' | b'@' | b'%') => {
            is_qualified_str(&key[1..]) || key[1..].starts_with(['$', '@', '%', '&'])
        }
        Some(b'&') | None => false,
        Some(_) => is_qualified_str(key) && !key.contains(['<', '\u{ab}']),
    }
}

/// [`qualified`] for a caller that holds both halves only as text: each half
/// goes through [`known_symbol`], so neither is re-interned per call.
// Cost: O(|pkg| + |name|) for the two lookups' hashes, then one memo probe.
pub fn qualified_text(pkg: impl NamePart, name: impl NamePart) -> Symbol {
    qualified(pkg.name_sym(), name.name_sym())
}

/// Whether `storage` names the type `name` declared in package `pkg`: it is
/// exactly `<pkg>::<name>`, or the `<pkg>::<name>\0<decl-id>` form of a
/// lexical type. Compares the texts in place: joining them would intern a name
/// for every pair asked about.
// Cost: O(|pkg| + |name|).
pub fn is_storage_of_member(storage: &str, pkg: &str, name: &str) -> bool {
    storage
        .strip_prefix(pkg)
        .and_then(|rest| rest.strip_prefix("::"))
        .and_then(|rest| rest.strip_prefix(name))
        .is_some_and(|rest| rest.is_empty() || rest.starts_with('\u{0}'))
}

/// Whether `pkg` is exactly `GLOBAL` (not the empty package; see
/// [`is_global_package`] for both), for a caller holding it in any form.
// Cost: O(|pkg|) for a text form's lookup hash, O(1) for a `Symbol`.
pub fn is_global_name(pkg: impl NamePart) -> bool {
    pkg.name_sym() == wk::global_package()
}

/// One half of a qualified name, whichever form the caller holds it in: a
/// `Symbol` is used as is, text goes through [`known_symbol`].
pub trait NamePart {
    fn name_sym(&self) -> Symbol;
}

impl NamePart for Symbol {
    fn name_sym(&self) -> Symbol {
        *self
    }
}

impl NamePart for str {
    fn name_sym(&self) -> Symbol {
        known_symbol(self)
    }
}

impl NamePart for String {
    fn name_sym(&self) -> Symbol {
        known_symbol(self)
    }
}

impl NamePart for std::borrow::Cow<'_, str> {
    fn name_sym(&self) -> Symbol {
        known_symbol(self)
    }
}

impl<T: NamePart + ?Sized> NamePart for &T {
    fn name_sym(&self) -> Symbol {
        (**self).name_sym()
    }
}

/// Whether `name` is a full name in or beside the package `storage`: the first
/// segment of `D::K::D::f` or `D::K::f` is not the `D::K::D` that `D` alone
/// means in `class D::K { my class D { } }`, and replacing it never ends.
///
/// `D::f` beside `D::D` can mean either; it is left to the inner package.
// Cost: O(n), n = length of `storage`.
pub fn is_full_name_near(name: &str, storage: Symbol) -> bool {
    let under = |package: Symbol| {
        name.strip_prefix(package.as_str())
            .is_some_and(|rest| rest.is_empty() || rest.starts_with("::"))
    };
    under(storage) || package_parent(storage).is_some_and(|p| is_qualified(p) && under(p))
}

/// `name`'s `Symbol`, looked up first and interned only when it has never been
/// seen: the per-execution counterpart of `Symbol::intern` for a path that
/// holds only text but almost always asks about an already-interned name (see
/// [`is_qualified_str`]).
// Cost: O(|name|) for the lookup's hash.
pub fn known_symbol(name: &str) -> Symbol {
    Symbol::lookup(name).unwrap_or_else(|| Symbol::intern(name))
}

/// Whether an `@` name addresses a package stash rather than a lexical pseudo-stash.
pub fn is_package_array(name: Symbol) -> bool {
    flags::of(name) & flags::PACKAGE_ARRAY != 0
}

/// Whether a `%` name addresses a package stash rather than a lexical pseudo-stash.
pub fn is_package_hash(name: Symbol) -> bool {
    flags::of(name) & flags::PACKAGE_HASH != 0
}

/// Whether `pkg` is a routine-scope mangled package name (`Pkg::&sub/arity`,
/// used for nested subs) rather than a real package, decided once per symbol.
///
/// Such a name must not be walked as a package chain, which is why every site
/// that reads `current_package` for a chain walk asks this too.
pub fn is_routine_scoped_package(pkg: Symbol) -> bool {
    flags::of(pkg) & flags::ROUTINE_SCOPED != 0
}

/// `key` with its package qualifier removed, keeping any sigil:
/// `$Foo::Bar::x` -> `$x`, `x` -> `x`. Built once per symbol.
///
/// The `our` store's unqualified-name index derives one of these for every
/// variable it records, and the hand-written form allocated a fresh `String`
/// to do it — 354,298 of the 1,390,603 `StrSearcher` constructions in a
/// ten-decode `JSON::Fast` profile came from that one derivation.
// Cost: O(1) on a hit (one atomic load from a symbol-indexed table); the
// first call per symbol scans and interns.
pub fn unqualified_part(key: Symbol) -> Symbol {
    static BARE: crate::symbol::SymbolSymMemo = crate::symbol::SymbolSymMemo::new();
    BARE.get_with(key, |text| {
        let (sigil, rest) = match text.as_bytes().first() {
            Some(b'$' | b'@' | b'%' | b'&') => text.split_at(1),
            _ => ("", text),
        };
        let bare = rest.rsplit("::").next().unwrap_or(rest);
        // The common case is an already-unqualified, sigil-less name, where
        // the answer is the key itself and there is nothing to intern.
        if sigil.is_empty() && bare.len() == text.len() {
            key
        } else {
            Symbol::intern(&format!("{sigil}{bare}"))
        }
    })
}

/// Whether `pkg` names no package at all — unset, or the default top-level
/// `GLOBAL`.
///
/// Two id compares. The spelling this replaces — `pkg.is_empty() || pkg ==
/// "GLOBAL"` against a `current_package()` clone — took the interpreter's
/// package `RwLock` and put the name on the heap to compare it against two
/// literals.
#[inline]
pub fn is_global_package(pkg: Symbol) -> bool {
    pkg == wk::empty_package() || pkg == wk::global_package()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn is_storage_of_member_compares_whole_names() {
        assert!(is_storage_of_member("A::B", "A", "B"));
        assert!(is_storage_of_member("A::B\u{0}12", "A", "B"));
        assert!(is_storage_of_member("X::A::B", "X::A", "B"));
        for other in ["B", "A::BC", "AA::B", "A::B::C", "A::", "A:B"] {
            assert!(!is_storage_of_member(other, "A", "B"), "{other}");
        }
    }

    #[test]
    fn is_qualified_str_agrees_with_the_symbol_flag() {
        for name in [
            "",
            "a",
            "a:b",
            "a:b::c",
            "Foo::Bar",
            "&Foo::bar",
            "Foo::Bar<x::y>",
            "infix:<::>",
            "term:<A::B>",
            "::",
            ":::",
            "trailing:",
            "Foo::&bar/2",
        ] {
            assert_eq!(
                is_qualified_str(name),
                is_qualified(Symbol::intern(name)),
                "{name:?}"
            );
        }
    }

    #[test]
    fn package_arrays_exclude_lexical_pseudo_stashes() {
        for name in [
            "@GLOBAL::a",
            "@OUR::a",
            "@PROCESS::a",
            "@P::a",
            "@CORE::P::a",
        ] {
            assert!(is_package_array(Symbol::intern(name)), "{name}");
        }
        for name in [
            "@MY::a",
            "@OUTER::a",
            "@CALLER::a",
            "@UNIT::a",
            "@a",
            "$P::a",
        ] {
            assert!(!is_package_array(Symbol::intern(name)), "{name}");
        }
    }

    #[test]
    fn package_hashes_exclude_lexical_pseudo_stashes() {
        for name in ["%GLOBAL::h", "%OUR::h", "%P::h", "%CORE::P::h"] {
            assert!(is_package_hash(Symbol::intern(name)), "{name}");
        }
        for name in [
            "%MY::h",
            "%OUTER::h",
            "%CALLER::h",
            "%h",
            "@P::h",
            "$P::h",
            "%__mutsu_outer::0:h",
        ] {
            assert!(!is_package_hash(Symbol::intern(name)), "{name}");
        }
    }

    #[test]
    fn a_pair_is_built_once_and_spelled_the_way_format_spelled_it() {
        let pkg = Symbol::intern("Foo::Bar");
        let name = Symbol::intern("Baz");
        let first = qualified(pkg, name);
        assert_eq!(first.as_str(), "Foo::Bar::Baz");
        // The memo hands back the identical symbol, not an equal rebuild.
        assert_eq!(first.id(), qualified(pkg, name).id());
        // ...including when the pair is reached from freshly interned copies.
        assert_eq!(
            first.id(),
            qualified(Symbol::intern("Foo::Bar"), Symbol::intern("Baz")).id()
        );
    }

    #[test]
    fn ancestors_walk_outwards_and_stop() {
        let walk: Vec<&str> = package_ancestors(Symbol::intern("A::B::C"))
            .map(|s| s.as_str())
            .collect();
        assert_eq!(walk, ["A::B::C", "A::B", "A"]);
        assert_eq!(package_ancestors(Symbol::intern("A")).count(), 1);
        assert_eq!(package_ancestors(wk::empty_package()).count(), 0);
    }

    #[test]
    fn classification_matches_the_string_form_it_replaces() {
        for name in ["A::B", "A", "", "::", "A::B::C", "a-b"] {
            let sym = Symbol::intern(name);
            assert_eq!(is_qualified(sym), name.contains("::"), "{name:?}");
            // Second call takes the memo, and must answer the same.
            assert_eq!(is_qualified(sym), name.contains("::"), "{name:?} memoized");
        }
    }

    #[test]
    fn a_routine_scope_mangled_package_is_not_a_package() {
        for pkg in ["Foo::&bar/2", "::&x", "Foo::Bar", "Foo", "", "&bar"] {
            let sym = Symbol::intern(pkg);
            let want = crate::str_scan::has_routine_scope_marker(pkg);
            assert_eq!(is_routine_scoped_package(sym), want, "{pkg:?}");
            // Second call takes the memo, and must answer the same.
            assert_eq!(is_routine_scoped_package(sym), want, "{pkg:?} memoized");
            // The two classifications share one table entry and must not
            // overwrite each other.
            assert_eq!(is_qualified(sym), pkg.contains("::"), "{pkg:?} qualified");
        }
    }

    #[test]
    fn the_unqualified_part_matches_the_string_form_it_replaces() {
        fn by_hand(key: &str) -> String {
            let (sigil, rest) = match key.as_bytes().first() {
                Some(b'$' | b'@' | b'%' | b'&') => key.split_at(1),
                _ => ("", key),
            };
            let bare = rest.rsplit("::").next().unwrap_or(rest);
            format!("{sigil}{bare}")
        }
        for key in [
            "$Foo::Bar::x",
            "x",
            "@Foo::a",
            "%h",
            "&Foo::f",
            "",
            "Foo::",
            "::x",
        ] {
            let sym = Symbol::intern(key);
            assert_eq!(unqualified_part(sym).as_str(), by_hand(key), "{key:?}");
            // Second call takes the memo, and must answer the same.
            assert_eq!(
                unqualified_part(sym).as_str(),
                by_hand(key),
                "{key:?} memoized"
            );
        }
    }

    #[test]
    fn only_the_two_no_package_spellings_are_global() {
        assert!(is_global_package(Symbol::intern("")));
        assert!(is_global_package(Symbol::intern("GLOBAL")));
        assert!(!is_global_package(Symbol::intern("GLOBALish")));
        assert!(!is_global_package(Symbol::intern("Foo")));
    }

    #[test]
    fn outermost_package_is_the_last_ancestor() {
        for (name, want) in [
            ("Foo::Bar::Baz", Some("Foo")),
            ("Foo::Bar", Some("Foo")),
            ("Foo", Some("Foo")),
            ("", None),
        ] {
            for _ in 0..2 {
                let got = outermost_package(Symbol::intern(name));
                assert_eq!(got, want.map(Symbol::intern), "{name:?}");
                assert_eq!(got, package_ancestors(Symbol::intern(name)).last());
            }
        }
    }
}
