//! The codepoint escapes of a regex (`\x[…]`, `\o[…]`, `\c[…]`).
//!
//! As in a string, the brackets may hold a comma-separated list, which is a
//! run of codepoints: `/\x[21,21]/` matches `!!`, and whitespace around each
//! number is allowed (`\x[ 61 , 62 ]`). The run is one atom, as a quoted
//! string is (`\x[61,62]**2` matches `abab`); rakudo's `.AST` shows it as one
//! `CharClass::Specified` with all the characters.

use crate::char_escape::{CharEscapeError, EscapeHome};

/// Read the body of the escape `letter` from `chars`, which stand after the
/// letter: the numbers it lists. A surrogate is still among them, because a
/// character class may use one as a range endpoint.
// Cost: O(k), k = length of the body.
pub fn take_codepoints(
    chars: &mut std::iter::Peekable<std::str::Chars<'_>>,
    letter: char,
) -> Result<Vec<u32>, CharEscapeError> {
    let body = crate::char_escape::escape_body(chars.clone());
    let escape = crate::char_escape::read(letter, &body)?;
    for _ in body[..escape.len].chars() {
        chars.next();
    }
    Ok(escape.codepoints)
}

/// [`take_codepoints`] as the text they spell.
// Cost: O(k), k = length of the body.
pub fn take_text(
    chars: &mut std::iter::Peekable<std::str::Chars<'_>>,
    letter: char,
) -> Result<String, CharEscapeError> {
    crate::char_escape::CharEscape {
        codepoints: take_codepoints(chars, letter)?,
        len: 0,
    }
    .text()
}

/// The atom of `\x61`, `\c[NAME]`, … (a run of codepoints) or of the negated
/// `\X61`, … (any other character).
// Cost: O(k), k = length of the body.
pub fn take_escape_atom(
    chars: &mut std::iter::Peekable<std::str::Chars<'_>>,
    letter: char,
    ignore_case: bool,
    ignore_mark: bool,
) -> Result<super::RegexAtom, CharEscapeError> {
    use super::{CharClass, ClassItem, RegexAtom};
    let text = take_text(chars, letter)?;
    let atom = if !letter.is_ascii_uppercase() {
        super::regex_parse::regex_single_quote_atom(text, ignore_case)
    } else if text.chars().nth(1).is_some() {
        negated_run(text)
    } else {
        RegexAtom::CharClass(CharClass {
            negated: true,
            items: text.chars().map(ClassItem::Char).collect(),
        })
    };
    Ok(codepoint_escape_atom(atom, ignore_case, ignore_mark))
}

/// The atom of a codepoint escape, given the text `rest` after it. Written
/// codepoints join into one grapheme (`\x0D\x0A`), but a carriage return does
/// not join the class `\n` (`\x0D\n`), and a quantifier is that of the escape
/// alone (`\x0D\x0A?`, `e\x301?`).
// Cost: O(1).
pub fn apart_from_the_next(
    atom: super::RegexAtom,
    rest: &std::iter::Peekable<std::str::Chars<'_>>,
) -> super::RegexAtom {
    use super::RegexAtom;
    let RegexAtom::Literal(c) = atom else {
        return atom;
    };
    let mut rest = rest.clone();
    let apart = match rest.next() {
        Some('\\') => c == '\r' && rest.next() == Some('n'),
        Some('?' | '*' | '+') => c == '\n' || unicode_normalization::char::is_combining_mark(c),
        _ => false,
    };
    if apart {
        RegexAtom::LiteralGrapheme(c.to_string().into())
    } else {
        atom
    }
}

/// The atom of `\r`, given the text `rest` after it: it joins `\n` into one
/// grapheme, but not a codepoint escape (`\r\x0A`).
// Cost: O(1).
pub fn apart_from_an_escape(rest: &std::iter::Peekable<std::str::Chars<'_>>) -> super::RegexAtom {
    use super::RegexAtom;
    let mut rest = rest.clone();
    if rest.next() == Some('\\') && matches!(rest.next(), Some('x' | 'c' | 'o')) {
        RegexAtom::LiteralGrapheme("\r".into())
    } else {
        RegexAtom::Literal('\r')
    }
}

/// `\C[CR,LF]`: the list is a run here too, so this is a character where that
/// run does not start.
// Cost: O(n), n = length of the run.
fn negated_run(run: String) -> super::RegexAtom {
    use super::{RegexAtom, RegexPattern};
    let not_the_run = RegexAtom::Lookaround {
        pattern: RegexPattern::single_token(super::regex_parse::regex_single_quote_atom(
            run, false,
        )),
        negated: true,
        is_behind: false,
    };
    RegexAtom::Group(sequence_of([not_the_run, RegexAtom::Any]))
}

/// The pattern that matches `atoms` one after the other.
// Cost: O(n), n = number of atoms.
pub fn sequence_of(atoms: impl IntoIterator<Item = super::RegexAtom>) -> super::RegexPattern {
    super::RegexPattern::from_syntax(super::RegexPatternSyntax {
        tokens: atoms
            .into_iter()
            .flat_map(|atom| super::RegexPattern::single_token(atom).tokens.clone())
            .collect(),
        anchor_start: false,
        anchor_end: false,
        ignore_case: false,
        ignore_mark: false,
        exact_mark: false,
    })
}

/// Leave the error of a malformed escape for the parse's caller.
// Cost: O(n), n = length of the message.
pub fn report_escape(error: &CharEscapeError, home: EscapeHome) {
    super::regex_parse::PENDING_REGEX_ERROR.with(|e| {
        *e.borrow_mut() = Some(crate::regex_diagnostics::make_char_escape_error(
            error, home,
        ))
    });
}

/// A codepoint escape's atom (`\x61`, `\x[61,62]`, `\o[141]`, `\c[NAME]`,
/// and the negated `\X`/`\O`/`\C`), made case-exact when the pattern is
/// `:i`: rakudo's `CharClass::Specified` names exact codepoints, which `:i`
/// does not fold (`"A" ~~ /:i \x61/` is `Nil`), unlike a quoted string
/// holding the same escape (#18777). Outside `:i` the atom is unchanged.
///
/// Under `:m` it is mark-exact the same way (`"á" ~~ /:m \x61/` is `Nil`,
/// `"á" ~~ /:m \x[E1]/` matches): the group is a mark-exact level
/// ([`mark_exact_level`], #18847).
// Cost: O(1).
pub fn codepoint_escape_atom(
    atom: super::RegexAtom,
    ignore_case: bool,
    ignore_mark: bool,
) -> super::RegexAtom {
    use super::{RegexAtom, RegexPattern};
    if !ignore_case && !ignore_mark {
        return atom;
    }
    let mut pattern = match atom {
        RegexAtom::Group(pattern) => pattern,
        atom => RegexPattern::single_token(atom),
    };
    pattern.ignore_case = false;
    pattern.ignore_mark = false;
    RegexAtom::Group(if ignore_mark {
        mark_exact_level(pattern)
    } else {
        pattern
    })
}

/// `pattern`, flagged as a mark-exact level inside a `:m` scope. Give the
/// changed syntax fresh derived slots so it cannot reuse a compiled program
/// from a pattern without the mark-exact level.
// Cost: O(1).
pub fn mark_exact_level(mut pattern: super::RegexPattern) -> super::RegexPattern {
    pattern.exact_mark = true;
    pattern.derived = Default::default();
    pattern
}
