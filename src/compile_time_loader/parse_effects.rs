//! The effects of a parse that a cache hit of its unit would skip, and the
//! packages whose bodies ran a declarator slang action (ADR-19959).

thread_local! {
    /// The packages whose bodies ran a declarator slang action in an
    /// in-process host on this thread (ADR-19959 slice 2): such a package
    /// composes when the parser closes it.
    static DECLARATOR_PACKAGES: std::cell::RefCell<std::collections::HashSet<String>> =
        std::cell::RefCell::new(std::collections::HashSet::new());
}

/// Note that an in-process slang host ran a declarator production's action in
/// the body of `package` (the statement package of the production). Kept by
/// package rather than counted per statement: the parse may run the action in
/// an attempt it backtracks from and keep the production's result.
// Cost: O(n) expected, n = length of `package`.
pub(crate) fn note_declarator_action(package: &str) {
    note_uncacheable_parse_effect();
    DECLARATOR_PACKAGES.with(|packages| {
        packages.borrow_mut().insert(package.to_string());
    });
}

thread_local! {
    /// How many parse-time effects a cache hit of the unit would skip have
    /// run on this thread so far ([`note_uncacheable_parse_effect`]).
    static UNCACHEABLE_PARSE_EFFECTS: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

/// Count an effect of the parse in progress that a cache hit of its unit
/// would skip: a declarator slang action (whose effects the parse alone
/// performs), a package composed at parse time (whose live type object no
/// cache entry carries, ADR-19959 §2.6). A module whose parse had one caches
/// neither its AST nor its bytecode ([`with_parse_effects`]).
// Cost: O(1).
pub(crate) fn note_uncacheable_parse_effect() {
    UNCACHEABLE_PARSE_EFFECTS.with(|count| count.set(count.get() + 1));
}

/// Run `parse`, a unit's parse, and tell whether it had an effect a cache
/// hit of the unit would skip ([`note_uncacheable_parse_effect`]). What a
/// nested unit's parse (a module it loads) has is that unit's own.
// Cost: O(1) besides `parse`.
pub(crate) fn with_parse_effects<T>(parse: impl FnOnce() -> T) -> (T, bool) {
    let outer = UNCACHEABLE_PARSE_EFFECTS.with(|count| count.replace(0));
    let result = parse();
    let own = UNCACHEABLE_PARSE_EFFECTS.with(|count| count.replace(outer));
    (result, own != 0)
}

/// Whether a declarator action ran in the body of `package`, forgetting it.
// Cost: O(n) expected, n = length of `package`.
pub(crate) fn take_declarator_action(package: &str) -> bool {
    DECLARATOR_PACKAGES.with(|packages| packages.borrow_mut().remove(package))
}
