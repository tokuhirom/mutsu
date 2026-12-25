//! Finding a named rule call with arguments in a regex's text.

/// Does `s` contain `<\w+\(.*\)>`: a named rule call whose arguments (on the
/// same line) close with `)>`?
// Cost: O(n^2) worst case, n = pattern length.
pub fn contains_named_rule_call_with_args(s: &str) -> bool {
    s.match_indices('<').any(|(at, _)| {
        let rest = &s[at + 1..];
        let word = rest
            .char_indices()
            .find(|&(_, c)| !is_word(c))
            .map_or(rest.len(), |(i, _)| i);
        word > 0
            && rest[word..].starts_with('(')
            && rest[word + 1..]
                .split('\n')
                .next()
                .is_some_and(|line| line.contains(")>"))
    })
}

/// Regex `\w`: alphanumerics, marks, connector punctuation and the joiners.
fn is_word(c: char) -> bool {
    use crate::ucd::gc::{GeneralCategory as Gc, general_category};
    c.is_alphanumeric()
        || matches!(general_category(c), Gc::Mn | Gc::Mc | Gc::Me | Gc::Pc)
        || c == '\u{200C}'
        || c == '\u{200D}'
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every string over `alphabet` up to `max_len` characters.
    fn all_strings(alphabet: &[char], max_len: usize) -> Vec<String> {
        let mut out = vec![String::new()];
        let mut layer = vec![String::new()];
        for _ in 0..max_len {
            layer = layer
                .iter()
                .flat_map(|s| {
                    alphabet.iter().map(move |c| {
                        let mut t = s.clone();
                        t.push(*c);
                        t
                    })
                })
                .collect();
            out.extend(layer.iter().cloned());
        }
        out
    }

    #[test]
    fn named_rule_call_scan_agrees_with_the_regex_it_replaced() {
        let re = regex::Regex::new(r"<\w+\(.*\)>").unwrap();
        for s in all_strings(&['<', 'a', '(', ')', '>', '\n', '\u{E9}', '-'], 7) {
            assert_eq!(
                contains_named_rule_call_with_args(&s),
                re.is_match(&s),
                "{s:?}"
            );
        }
    }
}
