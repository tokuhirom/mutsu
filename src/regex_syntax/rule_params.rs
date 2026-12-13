//! The declaration block a rule's runtime parameters put in front of its
//! pattern text (see `runtime::regex::regex_rule_params`), as far as the
//! structural regex parser reads it (#20250).

/// Opens and closes the declaration block of a rule's runtime parameters at
/// the start of its pattern text. A reserved control character, like
/// `NON_DECLARATIVE_INTERP_MARK`: it never appears in written pattern source
/// and never survives the structural parser.
pub(crate) const RULE_PARAMS_MARK: char = '\u{2}';

/// Split a pattern text into the runtime parameter names its leading
/// declaration block declares and the text after the block; `None` when it
/// has no block.
// Cost: O(n), n = the block's length.
pub(crate) fn split_rule_params(text: &str) -> Option<(impl Iterator<Item = &str>, &str)> {
    let rest = text.strip_prefix(RULE_PARAMS_MARK)?;
    let end = rest.find(RULE_PARAMS_MARK)?;
    Some((
        rest[..end].split(' ').filter(|n| !n.is_empty()),
        &rest[end + RULE_PARAMS_MARK.len_utf8()..],
    ))
}
