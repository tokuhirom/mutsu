//! `:i` literals whose case fold may change length.
//!
//! `ß` folds to `ss` and `ﬁ` to `fi`, so under `:i` a run of literals has to
//! be compared as one text: `/:i strasse/` matches `Straße`, where the two `s`
//! of the pattern are one character of the subject. [`join_case_runs`] makes
//! such a run one [`RegexAtom::LiteralGrapheme`] when the pattern is built, and
//! [`casefold_text_end`] compares it. The subject itself is never folded, so
//! every other atom (`.`, `\w`, a class) still sees its characters.

use super::types::{RegexAtom, RegexPatternSyntax, RegexQuant, RegexToken};
use crate::builtins::unicode::full_case_fold;

/// The characters one character case-folds to (Unicode full case folding).
/// Allocates nothing.
// Cost: O(1).
pub fn casefold_iter(c: char) -> CaseFolded {
    if c.is_ascii() {
        CaseFolded::One(Some(c.to_ascii_lowercase()))
    } else {
        match full_case_fold(c as u32) {
            Some(text) => CaseFolded::Text(text.chars()),
            None => CaseFolded::Lower(c.to_lowercase()),
        }
    }
}

/// See [`casefold_iter`].
pub enum CaseFolded {
    One(Option<char>),
    Text(std::str::Chars<'static>),
    Lower(std::char::ToLowercase),
}

impl Iterator for CaseFolded {
    type Item = char;

    // Cost: O(1).
    fn next(&mut self) -> Option<char> {
        match self {
            CaseFolded::One(c) => c.take(),
            CaseFolded::Text(chars) => chars.next(),
            CaseFolded::Lower(chars) => chars.next(),
        }
    }
}

/// Where the subject text that is `text` in any case ends when it starts at
/// `pos`: only whole characters of the subject count, so `t` is not found in
/// `ﬆ`. The caller checks that both ends are grapheme boundaries.
// Cost: O(n), n = length of `text`.
pub fn casefold_text_end(chars: &[char], pos: usize, text: &str) -> Option<usize> {
    let mut wanted = text.chars().flat_map(casefold_iter).peekable();
    let mut end = pos;
    while wanted.peek().is_some() {
        for folded in casefold_iter(*chars.get(end)?) {
            if wanted.next() != Some(folded) {
                return None;
            }
        }
        end += 1;
    }
    Some(end)
}

/// The text of a token that is nothing but literal text matched once.
fn plain_text(token: &RegexToken, ignore_case: bool, out: &mut String) -> bool {
    let plain = matches!(token.quant, RegexQuant::One)
        && token.named_capture.is_none()
        && token.secondary_named_capture.is_none()
        && token.hash_capture.is_none()
        && !token.force_list_capture
        && !token.subrule_call_capture
        && !token.sym_literal_capture
        && token.separator.is_none();
    if !plain {
        return false;
    }
    match &token.atom {
        RegexAtom::Literal(c) => out.push(*c),
        RegexAtom::LiteralGrapheme(text) => out.push_str(text),
        // `s "s"`, `s [s]`: a group that is text alone is part of the run.
        RegexAtom::Group(inner)
            if inner.ignore_case == ignore_case
                && !inner.ignore_mark
                && !inner.exact_mark
                && !inner.anchor_start
                && !inner.anchor_end
                && !inner.tokens.is_empty() =>
        {
            let start = out.len();
            for token in &inner.tokens {
                if !plain_text(token, ignore_case, out) {
                    out.truncate(start);
                    return false;
                }
            }
        }
        _ => return false,
    }
    true
}

/// Whether some character of a subject can stand for several of `text`, or the
/// other way round. A pair of ASCII letters is one of the five that a ligature
/// or `ß` folds to; any other text is compared as a whole to be safe.
// Cost: O(n), n = length of `text`.
fn may_change_length(text: &str) -> bool {
    !text.is_ascii()
        || text.as_bytes().windows(2).any(|pair| {
            matches!(
                (pair[0].to_ascii_lowercase(), pair[1].to_ascii_lowercase()),
                (b's', b's' | b't') | (b'f', b'f' | b'i' | b'l')
            )
        })
}

/// Join each run of literals of a `:i` level that [`may_change_length`] into
/// one atom. Under `:m` the marks are compared atom by atom, so its literals
/// stay apart.
// Cost: O(t), t = the literal text of the level.
pub fn join_case_runs(syntax: &mut RegexPatternSyntax) {
    if !syntax.ignore_case || syntax.ignore_mark {
        return;
    }
    let mut from = 0;
    while from < syntax.tokens.len() {
        let mut text = String::new();
        let mut to = from;
        while let Some(token) = syntax.tokens.get(to)
            && token.from_runtime_interpolation == syntax.tokens[from].from_runtime_interpolation
            && plain_text(token, syntax.ignore_case, &mut text)
        {
            to += 1;
        }
        if to > from && may_change_length(&text) {
            let already =
                to == from + 1 && matches!(syntax.tokens[from].atom, RegexAtom::LiteralGrapheme(_));
            if !already {
                syntax.tokens[from].atom = RegexAtom::LiteralGrapheme(text.into());
                syntax.tokens.drain(from + 1..to);
            }
            from += 1;
        } else {
            // A quantified literal is a text of its own: `/:i ß+/`.
            if to == from
                && let RegexAtom::Literal(c) = syntax.tokens[from].atom
                && !c.is_ascii()
            {
                syntax.tokens[from].atom = RegexAtom::LiteralGrapheme(c.to_string().into());
            }
            from = to.max(from + 1);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn end(subject: &str, text: &str) -> Option<usize> {
        let chars: Vec<char> = subject.chars().collect();
        casefold_text_end(&chars, 0, text)
    }

    #[test]
    fn a_text_ends_with_a_whole_character() {
        assert_eq!(end("Straße!", "STRASSE"), Some(6));
        assert_eq!(end("ss", "ß"), Some(2));
        assert_eq!(end("\u{1E9E}", "ß"), Some(1));
        assert_eq!(end("ß", "s"), None);
        assert_eq!(end("\u{131}", "i"), None);
        assert_eq!(end("s", "ss"), None);
    }

    #[test]
    fn only_a_text_that_can_change_length_is_joined() {
        for text in ["ss", "aSt", "ﬁ", "x fl"] {
            assert!(may_change_length(text), "{text}");
        }
        for text in ["", "s", "abc", "ts", "if"] {
            assert!(!may_change_length(text), "{text}");
        }
    }
}
