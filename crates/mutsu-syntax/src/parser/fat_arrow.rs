//! The two spellings of the pair arrow: `=>` and `⇒`.

use super::parse_result::PError;
use super::stmt::LINE_ENDS;

/// Reads the arrow of a pair at the start of a text.
pub(in crate::parser) trait FatArrow {
    /// Whether the text starts with `=>` or `⇒`.
    fn starts_with_fat_arrow(&self) -> bool;
    /// The text behind the `=>` or `⇒` it starts with.
    fn after_fat_arrow(&self) -> Option<&str>;
    /// Whether the word in front of the text is the key of a pair, which quotes
    /// it (`pi => 5`): the arrow has to stand on the word's own line, as
    /// rakudo's `<?before \h* '=>'>` says. Behind a newline the word is a term.
    fn quotes_word_before(&self) -> bool;
}

impl FatArrow for str {
    // Cost: O(1).
    fn starts_with_fat_arrow(&self) -> bool {
        self.after_fat_arrow().is_some()
    }

    // Cost: O(1).
    fn after_fat_arrow(&self) -> Option<&str> {
        // `=>=` is the assignment metaoperator over the pair infix.
        self.strip_prefix("=>")
            .filter(|after| !after.starts_with('=') || after.starts_with("=="))
            .or_else(|| self.strip_prefix('⇒'))
    }

    // Cost: O(w), w = the white space in front of the arrow.
    fn quotes_word_before(&self) -> bool {
        self.trim_start_matches(|c: char| c.is_whitespace() && !LINE_ENDS.contains(&c))
            .starts_with_fat_arrow()
    }
}

/// Refuses the pair of a quoted word that has no value (`a => ;`). `behind` is
/// the text behind the word. rakudo looks for the pair's value only behind a
/// glued arrow (`a=> ;`), and finds an arrow without a term otherwise.
// Cost: O(w), w = white space around the arrow.
pub(in crate::parser) fn require_value(behind: &str) -> Result<(), PError> {
    let Some(after) = behind.trim_start().after_fat_arrow() else {
        return Ok(());
    };
    let next = after.trim_start();
    let ends = next.is_empty() || next.starts_with([';', ')', ']', '}']);
    if ends && !behind.starts_with_fat_arrow() {
        return Err(PError::fatal_infix_in_term_position("=>", after));
    }
    Ok(())
}
