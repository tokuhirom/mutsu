//! Where `Cannot use variable $x in declaration to initialize itself` points:
//! at the name in the declaration (`my <HERE>$x = $x + 1`). The parser reports
//! the line only.

/// The byte offset of the first declaration of `name` from byte `from` on whose
/// initializer uses `name` again.
// Cost: O(u * s), u = uses of `name`, s = length of `source`.
pub(super) fn find_self_initialized(source: &str, from: usize, name: &str) -> Option<usize> {
    let word_char = |c: char| c.is_alphanumeric() || matches!(c, '_' | '-' | '\'');
    let uses: Vec<usize> = source[from..]
        .match_indices(name)
        .map(|(at, _)| from + at)
        .filter(|at| !source[at + name.len()..].starts_with(word_char))
        .collect();
    uses.iter().enumerate().find_map(|(nth, &at)| {
        // Behind a declarator, or behind the type that follows one.
        let lead = source[..at].trim_end();
        if lead.len() == at || !lead.ends_with(|c: char| word_char(c) || matches!(c, ']' | ')')) {
            return None;
        }
        // An initializer, with traits or a shape ahead of it or not.
        let next = *uses.get(nth + 1)?;
        let between = &source[at + name.len()..next];
        (between.contains('=') && !between.contains(';')).then_some(at)
    })
}
