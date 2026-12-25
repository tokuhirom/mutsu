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
    RegexPattern::from_syntax(RegexPatternSyntax {
        tokens: vec![RegexToken {
            atom,
            quant: RegexQuant::One,
            named_capture: None,
            secondary_named_capture: None,
            hash_capture: None,
            force_list_capture: false,
            ratchet: false,
            frugal: false,
            separator: None,
            from_runtime_interpolation: false,
            subrule_call_capture: false,
            sym_literal_capture: false,
            keeps_backtracking: false,
        }],
        anchor_start: false,
        anchor_end: false,
        ignore_case,
        ignore_mark: false,
        exact_mark: false,
    })
}

#[cfg(test)]
#[path = "regex_casefold_tests.rs"]
mod tests;
