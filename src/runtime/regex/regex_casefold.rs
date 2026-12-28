use super::super::*;
use crate::regex_syntax::case_runs::casefold_iter;

/// Whether two character sequences have the same case-folded spelling.
///
/// Regex atoms, graphemes and named literal fallbacks must not each grow their
/// own notion of `:i`. It runs once per `:i` literal attempt, and
/// [`casefold_iter`] allocates nothing.
// Cost: O(n), n = the longer sequence's length.
pub(super) fn casefold_eq(
    left: impl IntoIterator<Item = char>,
    right: impl IntoIterator<Item = char>,
) -> bool {
    left.into_iter()
        .flat_map(casefold_iter)
        .eq(right.into_iter().flat_map(casefold_iter))
}

/// A level of the one plain (unquantified, uncaptured) token `atom`.
// Cost: O(1).
pub(super) fn one_atom_pattern(atom: RegexAtom, ignore_case: bool) -> RegexPattern {
    RegexPattern::of_tokens(vec![RegexToken::new(atom)], ignore_case, false)
}

#[cfg(test)]
#[path = "regex_casefold_tests.rs"]
mod tests;
