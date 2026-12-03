//! The source excerpt a compile error shows around `<HERE>`: rakudo's
//! `prepost-of-pos`, shared by `Origin::Source.prepost-of-pos` and the
//! `.pre`/`.post` a CHECK-time `X::Comp` carries.

/// How many characters of the line the excerpt shows on each side.
pub(crate) const PREPOST_CHARS: usize = 40;

/// The text before and after the character offset `pos` of `orig`, each at
/// most [`PREPOST_CHARS`] characters and cut at the line boundary, with
/// `<BOL>` / `<EOL>` standing for an empty side.
// Cost: O(n), n = length of `orig`.
pub(crate) fn prepost_of_pos(orig: &str, pos: usize) -> (String, String) {
    let chars: Vec<char> = orig.chars().collect();
    let pos = pos.min(chars.len());
    let before = &chars[pos.saturating_sub(PREPOST_CHARS)..pos];
    let pre: String = before
        .iter()
        .skip(before.iter().rposition(|c| *c == '\n').map_or(0, |i| i + 1))
        .collect();
    let post: String = chars[pos..chars.len().min(pos + PREPOST_CHARS)]
        .iter()
        .take_while(|c| **c != '\n')
        .collect();
    let side = |text: String, empty: &str| {
        if text.is_empty() {
            empty.to_string()
        } else {
            text
        }
    };
    (side(pre, "<BOL>"), side(post, "<EOL>"))
}

#[cfg(test)]
mod tests {
    use super::prepost_of_pos;

    #[test]
    fn cuts_at_the_line_and_the_width() {
        assert_eq!(
            prepost_of_pos("sub f(Int $x) {}; f(\"hi\")", 18),
            ("sub f(Int $x) {}; ".to_string(), "f(\"hi\")".to_string())
        );
        let line = format!("a\n{}x{}\nb", "p".repeat(50), "q".repeat(50));
        let (pre, post) = prepost_of_pos(&line, 52);
        assert_eq!(pre, "p".repeat(40));
        assert_eq!(post, format!("x{}", "q".repeat(39)));
        assert_eq!(
            prepost_of_pos("ab\ncd", 3),
            ("<BOL>".to_string(), "cd".to_string())
        );
        assert_eq!(
            prepost_of_pos("ab\ncd", 2),
            ("ab".to_string(), "<EOL>".to_string())
        );
    }
}
