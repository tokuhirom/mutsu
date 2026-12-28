//! The two spellings of the pair arrow: `=>` and `⇒`.

/// Reads the arrow of a pair at the start of a text.
pub(in crate::parser) trait FatArrow {
    /// Whether the text starts with `=>` or `⇒`.
    fn starts_with_fat_arrow(&self) -> bool;
    /// The text behind the `=>` or `⇒` it starts with.
    fn after_fat_arrow(&self) -> Option<&str>;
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
}
