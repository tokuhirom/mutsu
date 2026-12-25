//! Character-class assertions of the source-level regex tree: `<[a..z]>`,
//! `<-[aeiou]>`, `<+alpha -[x]>`, modelled after rakudo's
//! `RakuAST::Regex::Assertion::CharClass` and its `CharClassElement::*`.
//!
//! Measured on rakudo 2026.09:
//!
//! ```text
//! $ raku -e 'say Q{/<[a..z\w]-[q]>/}.AST'
//! ... Assertion::CharClass.new(
//!       CharClassElement::Enumeration.new(elements => (
//!         CharClassEnumerationElement::Range.new(from => 97, to => 122),
//!         CharClass::Word.new)),
//!       CharClassElement::Enumeration.new(negated => True, elements => (
//!         CharClassEnumerationElement::Character.new("q"))))
//! ```

use super::{BackslashClass, CharClassAtom, Parser, RegexNode};

/// One `+`/`-` term of a character-class assertion.
#[derive(Debug, Clone, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum CharClassElement {
    /// `[...]`
    Enumeration {
        negated: bool,
        elements: Vec<EnumerationElement>,
    },
    /// A named rule (`alpha` in `<+alpha>`).
    Rule { name: String, negated: bool },
    /// A Unicode property (`:Lu` in `<-:Lu>`); `inverted` is its `!`
    /// (`<:!Lu>`), `negated` the term's `-`.
    Property {
        name: String,
        negated: bool,
        inverted: bool,
        /// The value it must have (`<:Script<Latin>>`, `<:Nv(1)>`).
        #[serde(default)]
        predicate: Option<PropertyPredicate>,
    },
}

/// The value a property must have, as written after its name.
#[derive(Debug, Clone, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum PropertyPredicate {
    /// `<Latin>`: the text between the angle brackets.
    Words(String),
    /// `(1)`: the text between the parentheses.
    Args(String),
}

/// One entry of an enumerated `[...]` class.
#[derive(Debug, Clone, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum EnumerationElement {
    Character(char),
    Range(char, char),
    /// A backslash class or a codepoint escape (`\w`, `\x41`).
    Class(CharClassAtom),
}

/// A character as enumeration source: a word character as itself, anything
/// else as a codepoint escape (a space would be insignificant, a `]` would
/// close the class).
// Cost: O(1).
fn enumeration_char(ch: char) -> String {
    if ch.is_alphanumeric() || ch == '_' {
        ch.to_string()
    } else {
        format!("\\x[{:X}]", ch as u32)
    }
}

impl CharClassElement {
    // Cost: O(n), n = number of enumerated entries.
    fn to_source(&self, first: bool) -> String {
        let (negated, body) = match self {
            Self::Enumeration { negated, elements } => {
                let body: String = elements
                    .iter()
                    .map(|element| match element {
                        EnumerationElement::Character(ch) => enumeration_char(*ch),
                        EnumerationElement::Range(from, to) => {
                            format!("{}..{}", enumeration_char(*from), enumeration_char(*to))
                        }
                        EnumerationElement::Class(CharClassAtom::Backslash {
                            class: BackslashClass::BackSpace,
                            negated,
                        }) => format!("\\{}", if *negated { 'B' } else { 'b' }),
                        EnumerationElement::Class(atom) => atom.to_enumeration_source(),
                    })
                    .collect::<Vec<_>>()
                    .join(" ");
                (*negated, format!("[{body}]"))
            }
            Self::Rule { name, negated } => (*negated, name.clone()),
            Self::Property {
                name,
                negated,
                inverted,
                predicate,
            } => (
                *negated,
                format!(
                    ":{}{name}{}",
                    if *inverted { "!" } else { "" },
                    match predicate {
                        None => String::new(),
                        Some(PropertyPredicate::Words(text)) => format!("<{text}>"),
                        Some(PropertyPredicate::Args(text)) => format!("({text})"),
                    }
                ),
            ),
        };
        // A leading positive rule needs its `+`: `<alpha>` is a subrule.
        let sign = match (negated, first, self) {
            (true, _, _) => "-",
            (false, true, Self::Enumeration { .. } | Self::Property { .. }) => "",
            (false, _, _) => "+",
        };
        format!("{sign}{body}")
    }
}

/// Regex source for a character-class assertion.
// Cost: O(n), n = total number of entries.
pub fn assertion_source(elements: &[CharClassElement]) -> String {
    let body: Vec<String> = elements
        .iter()
        .enumerate()
        .map(|(index, element)| element.to_source(index == 0))
        .collect();
    format!("<{}>", body.join(" "))
}

impl Parser {
    /// Parse a character-class assertion at `<`. Returns `None`, with the
    /// position restored, for any other angle form and for an unmodelled
    /// entry (a property with an argument `<:Nv(1)>`, an unescaped `a-z`
    /// range).
    // Cost: O(k), k = length of the assertion.
    pub(super) fn parse_char_class_assertion(&mut self) -> Option<RegexNode> {
        let start = self.pos;
        let parsed = self.parse_char_class_elements();
        if parsed.is_none() {
            self.pos = start;
        }
        parsed.map(RegexNode::CharClassAssertion)
    }

    fn parse_char_class_elements(&mut self) -> Option<Vec<CharClassElement>> {
        self.pos += 1; // '<'
        let mut elements = Vec::new();
        // A leading `.` is the implicit positive half of character-class
        // arithmetic. Rakudo omits it from the RakuAST model; the following
        // subtraction/union terms carry the source-level node structure.
        if self.consume_if('.') {
            self.skip_whitespace();
        }
        loop {
            self.skip_whitespace();
            if self.consume_if('>') {
                break;
            }
            let negated = match self.chars.get(self.pos).copied()? {
                '-' => {
                    self.pos += 1;
                    true
                }
                '+' => {
                    self.pos += 1;
                    false
                }
                // Only the first term may omit its sign, and only a `[` or
                // a property (`<alpha>` is a subrule).
                '[' | ':' if elements.is_empty() => false,
                _ => return None,
            };
            self.skip_whitespace();
            if self.consume_if('[') {
                elements.push(CharClassElement::Enumeration {
                    negated,
                    elements: self.parse_enumeration()?,
                });
            } else if self.consume_if(':') {
                let inverted = self.consume_if('!');
                let name = self.parse_class_name()?;
                let predicate = self.parse_property_predicate()?;
                elements.push(CharClassElement::Property {
                    name,
                    negated,
                    inverted,
                    predicate,
                });
            } else {
                let name = self.parse_class_name()?;
                elements.push(CharClassElement::Rule { name, negated });
            }
        }
        (!elements.is_empty()).then_some(elements)
    }

    /// The `<Latin>` or `(1)` after a property's name, if any. `None` (not an
    /// absent predicate) for a form the tree does not model.
    // Cost: O(k), k = length of the predicate.
    fn parse_property_predicate(&mut self) -> Option<Option<PropertyPredicate>> {
        let (open, close) = match self.chars.get(self.pos) {
            Some('<') => ('<', '>'),
            Some('(') => ('(', ')'),
            Some('[') => return None,
            _ => return Some(None),
        };
        let start = self.pos + 1;
        let mut depth = 1usize;
        let mut end = start;
        while let Some(&c) = self.chars.get(end) {
            if c == open {
                depth += 1;
            } else if c == close {
                depth -= 1;
                if depth == 0 {
                    break;
                }
            }
            end += 1;
        }
        if depth != 0 {
            return None;
        }
        let text: String = self.chars[start..end].iter().collect();
        self.pos = end + 1;
        Some(Some(if open == '<' {
            PropertyPredicate::Words(text)
        } else {
            PropertyPredicate::Args(text)
        }))
    }

    /// The identifier naming a rule or property term. A hyphen followed by a
    /// letter continues the name (`+name-sep`); any other `-` is the operator.
    // Cost: O(k), k = length of the name.
    fn parse_class_name(&mut self) -> Option<String> {
        let name_start = self.pos;
        while let Some(&c) = self.chars.get(self.pos) {
            let hyphen = c == '-'
                && self.pos != name_start
                && self
                    .chars
                    .get(self.pos + 1)
                    .is_some_and(|next| next.is_alphabetic() || *next == '_');
            if !(c.is_alphanumeric() || c == '_' || hyphen) {
                break;
            }
            self.pos += 1;
        }
        (self.pos != name_start).then(|| self.chars[name_start..self.pos].iter().collect())
    }

    /// The entries of a `[...]` class, after its `[`, through its `]`.
    // Cost: O(k), k = length of the class.
    fn parse_enumeration(&mut self) -> Option<Vec<EnumerationElement>> {
        let mut elements = Vec::new();
        loop {
            self.skip_plain_whitespace();
            let ch = self.chars.get(self.pos).copied()?;
            if ch == ']' {
                self.pos += 1;
                return Some(elements);
            }
            let mut from_surrogate = false;
            let element = if ch == '\\'
                && let Some(space) = self
                    .chars
                    .get(self.pos + 1)
                    .copied()
                    .filter(|c| c.is_whitespace())
            {
                // `[\ ]`: an escaped whitespace character is that character
                // here, though outside a class it is an "unspace" error.
                self.pos += 2;
                EnumerationElement::Character(space)
            } else if ch == '\\' {
                if self.parse_surrogate_escape().is_some() {
                    // `\xD800..\xE000`: the range starts at the first scalar
                    // value above the surrogates; a lone surrogate is no
                    // element (the caller keeps the pattern as text).
                    self.skip_plain_whitespace();
                    if !self.chars[self.pos..].starts_with(&['.', '.']) {
                        return None;
                    }
                    from_surrogate = true;
                    EnumerationElement::Character('\u{E000}')
                } else {
                    self.parse_enumeration_escape()?
                }
            } else {
                // `-` is literal only at an edge: `a-z` is rakudo's
                // "Unsupported use of - as character range".
                // Plain whitespace between the `-` and the closing `]` does
                // not make it interior (`<[ _ - ]>`).
                if ch == '-'
                    && !elements.is_empty()
                    && self.chars[self.pos + 1..]
                        .iter()
                        .find(|c| !c.is_whitespace())
                        .is_some_and(|next| *next != ']')
                {
                    return None;
                }
                self.pos += 1;
                EnumerationElement::Character(ch)
            };
            // `a..z`
            let before_range = self.pos;
            self.skip_plain_whitespace();
            if self.chars.get(self.pos) == Some(&'.') && self.chars.get(self.pos + 1) == Some(&'.')
            {
                self.pos += 2;
                self.skip_plain_whitespace();
                let from = single_char(&element)?;
                let mut to_surrogate = false;
                let to = match self.chars.get(self.pos).copied()? {
                    '\\' => match self.parse_surrogate_escape() {
                        // `..\xD8FF`: no string holds a surrogate, so the
                        // range ends at the last scalar value below them.
                        Some(_) => {
                            to_surrogate = true;
                            '\u{D7FF}'
                        }
                        None => single_char(&self.parse_enumeration_escape()?)?,
                    },
                    ']' => return None,
                    ch => {
                        self.pos += 1;
                        ch
                    }
                };
                if from_surrogate && to_surrogate {
                    // `\xD800..\xDBFF`: both ends are surrogates, so no scalar
                    // value is in the range; rakudo accepts it as empty.
                    continue;
                }
                if from > to {
                    return None;
                }
                elements.push(EnumerationElement::Range(from, to));
            } else {
                self.pos = before_range;
                elements.push(element);
            }
        }
    }

    /// A `\xHHHH` / `\x[HHHH]` escape at the cursor naming a surrogate
    /// (U+D800..U+DFFF), which a Rust `char` cannot hold. Consumes it and
    /// returns `Some(())` only then; any other text leaves the cursor alone.
    // Cost: O(k), k = length of the escape.
    fn parse_surrogate_escape(&mut self) -> Option<()> {
        let rest = self.chars.get(self.pos..)?;
        if !matches!(rest, ['\\', 'x' | 'X', ..]) {
            return None;
        }
        let (digits_at, bracketed) = match rest.get(2) {
            Some('[') => (3, true),
            _ => (2, false),
        };
        let digits: String = rest[digits_at..]
            .iter()
            .take_while(|c| c.is_ascii_hexdigit())
            .collect();
        let end = digits_at + digits.len() + usize::from(bracketed);
        if bracketed && rest.get(end - 1) != Some(&']') {
            return None;
        }
        let value = u32::from_str_radix(&digits, 16).ok()?;
        if !(0xD800..=0xDFFF).contains(&value) || rest[0] == 'X' {
            return None;
        }
        self.pos += end;
        Some(())
    }

    /// An escape inside `[...]`: a class (`\w`, `\x41`) or an escaped
    /// character (`\]`).
    // Cost: O(k), k = length of the escape.
    fn parse_enumeration_escape(&mut self) -> Option<EnumerationElement> {
        if let Some(letter @ ('b' | 'B')) = self.chars.get(self.pos + 1).copied() {
            self.pos += 2;
            return Some(EnumerationElement::Class(CharClassAtom::Backslash {
                class: BackslashClass::BackSpace,
                negated: letter == 'B',
            }));
        }
        if let Some(&letter) = self.chars.get(self.pos + 1)
            && (letter.is_alphanumeric() || letter == '_')
            && BackslashClass::from_letter(letter).is_none()
            && match letter {
                'c' | 'C' => false,
                'x' | 'X' | 'o' | 'O' => {
                    !crate::char_escape::has_number(letter, self.chars.get(self.pos + 2).copied())
                }
                _ => true,
            }
        {
            self.pos += 2;
            return Some(EnumerationElement::Character(letter));
        }
        match self.parse_escape()? {
            RegexNode::CharClass(atom) => Some(EnumerationElement::Class(atom)),
            RegexNode::Literal(text) => {
                let mut chars = text.chars();
                let ch = chars.next()?;
                chars
                    .next()
                    .is_none()
                    .then_some(EnumerationElement::Character(ch))
            }
            _ => None,
        }
    }
}

/// The one character an entry denotes, for a range endpoint.
// Cost: O(1).
fn single_char(element: &EnumerationElement) -> Option<char> {
    match element {
        EnumerationElement::Character(ch) => Some(*ch),
        EnumerationElement::Class(CharClassAtom::Specified {
            characters,
            negated: false,
        }) => {
            let mut chars = characters.chars();
            let ch = chars.next()?;
            chars.next().is_none().then_some(ch)
        }
        // `\0`, `\t`, `\e`, `\f`, `\r`, `\b` each denote one character
        // (`<[\0..\xFF]>`); `\n`, `\s`, `\d`, ... are not range endpoints.
        EnumerationElement::Class(CharClassAtom::Backslash {
            class,
            negated: false,
        }) => match class {
            BackslashClass::Nul => Some('\0'),
            BackslashClass::Tab => Some('\t'),
            BackslashClass::Escape => Some('\u{1b}'),
            BackslashClass::FormFeed => Some('\u{0c}'),
            BackslashClass::CarriageReturn => Some('\r'),
            BackslashClass::BackSpace => Some('\u{08}'),
            _ => None,
        },
        _ => None,
    }
}

/// Whether `name` is the identifier of a rule or property term: word
/// characters, with a hyphen allowed before a letter (`name-sep`).
// Cost: O(|name|).
pub fn is_class_name(name: &str) -> bool {
    let chars: Vec<char> = name.chars().collect();
    !chars.is_empty()
        && chars.iter().enumerate().all(|(at, &c)| {
            c.is_alphanumeric()
                || c == '_'
                || (c == '-'
                    && at > 0
                    && chars
                        .get(at + 1)
                        .is_some_and(|next| next.is_alphabetic() || *next == '_'))
        })
}
