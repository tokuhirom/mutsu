//! Character-class atoms of the source-level regex tree, modelled after
//! rakudo's `RakuAST::Regex::CharClass::*` nodes:
//!
//! - the backslash classes (`\d`, `\w`, `\N`, `\h`, `\0`, ...), each with its
//!   upper-case negation;
//! - the `.` wildcard (`CharClass::Any`);
//! - the codepoint escapes `\x41`, `\o[101]`, `\c[SPACE]` and their negated
//!   upper-case forms, which rakudo keeps only as the characters they denote
//!   (`CharClass::Specified`).
//!
//! Measured on rakudo 2026.09:
//!
//! ```text
//! $ raku -e 'say Q{/\W\x[41,42]/}.AST'
//! ... RakuAST::Regex::CharClass::Word.new(negated => True),
//!     RakuAST::Regex::CharClass::Specified.new(characters => "AB") ...
//! ```

use super::{Parser, RegexNode};
use crate::char_escape::escape_body;

/// A backslash character class (`\d`, `\w`, ...). `Nul` (`\0`) has no
/// negated spelling.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum BackslashClass {
    Digit,
    Word,
    Space,
    Newline,
    HorizontalSpace,
    VerticalSpace,
    Tab,
    Escape,
    FormFeed,
    CarriageReturn,
    BackSpace,
    Nul,
}

impl BackslashClass {
    const ALL: [(Self, char); 12] = [
        (Self::Digit, 'd'),
        (Self::Word, 'w'),
        (Self::Space, 's'),
        (Self::Newline, 'n'),
        (Self::HorizontalSpace, 'h'),
        (Self::VerticalSpace, 'v'),
        (Self::Tab, 't'),
        (Self::Escape, 'e'),
        (Self::FormFeed, 'f'),
        (Self::CarriageReturn, 'r'),
        (Self::BackSpace, 'b'),
        (Self::Nul, '0'),
    ];

    /// The class a backslash letter names, and whether the letter is the
    /// negated (upper-case) spelling.
    // Cost: O(1).
    pub fn from_letter(letter: char) -> Option<(Self, bool)> {
        Self::ALL.iter().find_map(|&(class, lower)| {
            if letter == lower {
                Some((class, false))
            } else if lower != '0' && letter == lower.to_ascii_uppercase() {
                Some((class, true))
            } else {
                None
            }
        })
    }

    /// The backslash letter that spells the class.
    // Cost: O(1).
    pub fn letter(self, negated: bool) -> char {
        let lower = match self {
            Self::Digit => 'd',
            Self::Word => 'w',
            Self::Space => 's',
            Self::Newline => 'n',
            Self::HorizontalSpace => 'h',
            Self::VerticalSpace => 'v',
            Self::Tab => 't',
            Self::Escape => 'e',
            Self::FormFeed => 'f',
            Self::CarriageReturn => 'r',
            Self::BackSpace => 'b',
            Self::Nul => '0',
        };
        if negated {
            lower.to_ascii_uppercase()
        } else {
            lower
        }
    }
}

/// A character-class atom outside an enumerated `<[...]>` class.
#[derive(Debug, Clone, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum CharClassAtom {
    Backslash {
        class: BackslashClass,
        negated: bool,
    },
    /// `.`
    Any,
    /// `\x41`, `\o101`, `\c[NAME]` (negated: `\X41`, ...). Only the denoted
    /// characters are kept, as rakudo does.
    Specified { characters: String, negated: bool },
}

impl CharClassAtom {
    /// Regex source that denotes the atom.
    // Cost: O(n), n = number of specified characters.
    pub fn to_source(&self) -> String {
        match self {
            Self::Backslash {
                class: BackslashClass::BackSpace,
                negated,
            } => {
                if *negated {
                    "<-[\\b]>".to_string()
                } else {
                    "<[\\b]>".to_string()
                }
            }
            Self::Backslash { class, negated } => format!("\\{}", class.letter(*negated)),
            Self::Any => ".".to_string(),
            Self::Specified {
                characters,
                negated,
            } => Self::specified_source(characters, *negated, true),
        }
    }

    /// Inside `<[...]>`, adjacent escapes denote one grapheme class entry.
    /// Preserve that spelling for a multi-codepoint specified entry.
    // Cost: O(n), n = number of specified characters.
    pub fn to_enumeration_source(&self) -> String {
        match self {
            Self::Specified {
                characters,
                negated,
            } => Self::specified_source(characters, *negated, false),
            _ => self.to_source(),
        }
    }

    // Cost: O(n), n = number of specified characters.
    fn specified_source(characters: &str, negated: bool, grouped: bool) -> String {
        let letter = if negated { 'X' } else { 'x' };
        let codepoints = characters
            .chars()
            .map(|ch| format!("{:X}", ch as u32))
            .collect::<Vec<_>>();
        if grouped {
            format!("\\{letter}[{}]", codepoints.join(","))
        } else {
            codepoints
                .into_iter()
                .map(|codepoint| format!("\\{letter}[{codepoint}]"))
                .collect()
        }
    }
}

impl Parser {
    /// Parse a backslash escape. A backslash class or a codepoint escape is a
    /// [`CharClassAtom`]; an escaped non-word character is that literal
    /// character. Backspace is recognized only inside an enumeration; other
    /// escapes stay on the runtime parser, which owns their diagnostics.
    // Cost: O(k), k = length of the escape.
    pub(super) fn parse_escape(&mut self) -> Option<RegexNode> {
        let start = self.pos;
        self.pos += 1; // '\'
        let escaped = self.chars.get(self.pos).copied()?;
        self.pos += 1;
        let node = match escaped {
            'x' | 'X' | 'o' | 'O' | 'c' | 'C' => self.parse_codepoints(escaped).map(|characters| {
                RegexNode::CharClass(CharClassAtom::Specified {
                    characters,
                    negated: escaped.is_ascii_uppercase(),
                })
            }),
            c => match BackslashClass::from_letter(c) {
                Some((BackslashClass::BackSpace, _)) => None,
                Some((class, negated)) => Some(RegexNode::CharClass(CharClassAtom::Backslash {
                    class,
                    negated,
                })),
                None if !c.is_alphanumeric() && c != '_' && !c.is_whitespace() => {
                    Some(RegexNode::Literal(c.to_string()))
                }
                None => None,
            },
        };
        if node.is_none() {
            self.pos = start;
        }
        node
    }

    /// The characters a `\x` / `\o` / `\c` escape denotes, after its letter.
    // Cost: O(k), k = length of the escape body.
    fn parse_codepoints(&mut self, letter: char) -> Option<String> {
        let body = escape_body(self.chars[self.pos..].iter().copied());
        let escape = crate::char_escape::read(letter, &body).ok()?;
        self.pos += body[..escape.len].chars().count();
        escape.text().ok()
    }
}
