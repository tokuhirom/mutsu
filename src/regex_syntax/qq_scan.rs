//! The structural parser's side of a `"..."` regex atom that lowers to a
//! match-time `QqInterp` thunk (#20250); `runtime::regex_qq_array_interp`
//! builds the atom and re-exports these.

use std::cell::Cell;

thread_local! {
    /// Set while `Interpreter::regex_qq_interp_atom` parses an atom's
    /// fallback, so that parse reads the atom as text instead of lowering it
    /// to a `QqInterp` again.
    pub(crate) static REGEX_QQ_FALLBACK_PARSE: Cell<bool> = const { Cell::new(false) };
}

/// The `"..."` atom opening with `opener` (already consumed) at the head of
/// `rest`, when the structural parser lowers it to a match-time
/// `RegexAtom::QqInterp`: its body, and how many more chars of `rest` it
/// spans (through the closing quote).
// Cost: O(n), n = the rest of the pattern (collected to scan for the closer).
pub(crate) fn regex_qq_interp_body(
    opener: char,
    rest: &std::iter::Peekable<std::str::Chars<'_>>,
) -> Option<(String, usize)> {
    if REGEX_QQ_FALLBACK_PARSE.with(Cell::get) {
        return None;
    }
    let chars: Vec<char> = std::iter::once(opener).chain(rest.clone()).collect();
    let close = crate::regex_qq_atoms::dq_atom_close(&chars, 0)?;
    let body: String = chars[1..close].iter().collect();
    (crate::regex_qq_atoms::body_wants_thunk(&body)
        || crate::regex_qq_atoms::body_reads_match_state(&body))
    .then_some((body, close))
}

/// Whether a `"..."` atom's fallback is being parsed (see
/// `Interpreter::regex_qq_interp_atom`): such a parse reads the atom as
/// text, so its trees are not the pattern's and must not enter the
/// text-keyed parse caches, where the enclosing pattern's own lookup (the
/// same text when the atom is the whole pattern) would find them.
// Cost: O(1).
pub(crate) fn in_regex_qq_fallback_parse() -> bool {
    REGEX_QQ_FALLBACK_PARSE.with(Cell::get)
}
