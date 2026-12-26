//! Comments in a regex source, as the blanks they stand for.

use std::borrow::Cow;

use crate::regex_atom_extent::{atom_end, brace_end, lookaround_body_start};

/// `pattern` with blanks in place of each comment, as many as the comment has
/// characters, so a position in the text stays what it was and a scan that
/// looks past blanks looks past a comment, too: a quantifier after one is that
/// of the atom before it (`a #`(x) +`).
///
/// A quantifier behind a bracketed comment right after a branch opener
/// (`|| #|{x}? 'b'`) quantifies nothing and is no error: rakudo drops it, as
/// `RegexTreeParser::parse_sequence` does. It becomes a blank as well.
// Cost: O(n), n = pattern length; O(1) more than the search for a `#` when
// there is none.
pub fn blank_comments(pattern: &str) -> Cow<'_, str> {
    if !pattern.contains('#') {
        return Cow::Borrowed(pattern);
    }
    let mut chars: Vec<char> = pattern.chars().collect();
    let mut after_opener = false;
    let mut i = 0;
    while let Some(&c) = chars.get(i) {
        if c == '#' {
            let (end, bracketed) = comment_end(&chars, i);
            blank(&mut chars[i..end]);
            i = end;
            if bracketed && after_opener {
                i += dropped_quantifier(&mut chars[end..]);
            }
            continue;
        }
        let start = i;
        i = match c {
            // Step into a group and into the pattern of a lookaround.
            '[' | '(' | ']' | ')' => i + 1,
            '<' if chars.get(i + 1) == Some(&'(') => i + 2,
            '<' => lookaround_body_start(&chars, i).unwrap_or_else(|| atom_end(&chars, i)),
            '{' => brace_end(&chars, i),
            ':' if crate::regex_source_scan::declares_at(&chars, i) => declaration_end(&chars, i),
            _ => atom_end(&chars, i),
        }
        .clamp(start + 1, chars.len());
        after_opener = matches!(c, '|' | '[' | '(') || (after_opener && c.is_whitespace());
    }
    Cow::Owned(chars.into_iter().collect())
}

/// The index after the comment at `start`, and whether brackets delimit it.
// Cost: O(n), n = length of the comment.
fn comment_end(chars: &[char], start: usize) -> (usize, bool) {
    let rest = &chars[start..];
    if let Some(span) = crate::source_comments::bracketed_comment_len(rest.iter().copied()) {
        return (start + span.chars, true);
    }
    let len = rest.iter().take_while(|c| **c != '\n').count();
    (start + len, false)
}

// Cost: O(n), n = length of `chars`.
fn blank(chars: &mut [char]) {
    for c in chars.iter_mut().filter(|c| **c != '\n') {
        *c = ' ';
    }
}

/// Blanks the quantifier `rest` starts with, after optional blanks. The answer
/// is the number of characters passed, `0` when there is no quantifier.
// Cost: O(b), b = leading blanks.
fn dropped_quantifier(rest: &mut [char]) -> usize {
    let at = rest.iter().take_while(|c| c.is_whitespace()).count();
    if !matches!(rest.get(at), Some('*' | '+' | '?')) {
        return 0;
    }
    let end = at + 1 + usize::from(rest.get(at + 1) == Some(&'?'));
    blank(&mut rest[at..end]);
    end
}

/// The index after the `;` that ends the declaration at `start`.
// Cost: O(n), n = length of the declaration.
fn declaration_end(chars: &[char], start: usize) -> usize {
    let mut i = start + 1;
    while let Some(&c) = chars.get(i) {
        i = match c {
            ';' => return i + 1,
            '{' => brace_end(chars, i),
            '\'' | '"' => atom_end(chars, i),
            _ => i + 1,
        };
    }
    chars.len()
}

#[cfg(test)]
mod tests {
    use super::blank_comments;

    #[test]
    fn a_comment_becomes_as_many_blanks() {
        for (source, blanked) in [
            ("a #`(x) +", "a       +"),
            ("a # it's\n b", "a       \n b"),
            ("[a #`[x] ]", "[a       ]"),
            ("<?before a #`(x) b>", "<?before a       b>"),
            ("a || #|{x}? 'b'", "a ||        'b'"),
            ("a #`((x)) b", "a         b"),
        ] {
            assert_eq!(blank_comments(source), blanked, "{source}");
        }
    }

    #[test]
    fn a_hash_that_opens_no_comment_stays() {
        for source in [
            "\\# b",
            "'#' b",
            "\"#\" b",
            "<[#]> b",
            "<-[#\"]>+ b",
            "{ '#' } b",
            ":my $x = '#'; b",
            "<foo('#')> b",
            "$( '#' ) b",
        ] {
            assert_eq!(blank_comments(source), source);
        }
    }
}
