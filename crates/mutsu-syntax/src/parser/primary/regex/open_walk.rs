//! A walk over a regex that misses its end, the way rakudo's grammar goes over
//! it: what the parse complains about on its way, and where it gives up. The
//! walk knows the shapes a regex is written in; one it does not know (a
//! variable in parentheses, `**` before a block) it leaves to the caller.

use crate::parser::helpers::is_raku_identifier_start;

/// A complaint after which the parse goes on.
#[derive(Clone, Copy)]
pub(super) enum Sorrow {
    /// `Unrecognized regex metacharacter`
    Metachar(char),
    /// `Null regex not allowed`
    Null,
    /// `Regex not terminated.`
    Unterminated,
}

/// What the parse gives up at.
#[derive(Clone, Copy)]
pub(super) enum Missing {
    /// The delimiter of the regex.
    Delimiter,
    /// The bracket that ends the group opened at this byte.
    Group(char, usize),
    /// The `>` of the assertion opened at this byte.
    Assertion(usize),
    /// The end of a quote opened at this byte.
    Quote(char, usize),
    /// The `}` of a block of code.
    Block,
    /// What a quantifier repeats.
    Quantified,
    /// The term after an infix, which the closing `/` is within code.
    Term,
}

/// What rakudo reports for the regex: each part with the byte it points at.
pub(super) struct Report {
    pub(super) sorrows: Vec<(Sorrow, usize)>,
    /// `None` when the regex ends after all.
    pub(super) panic: Option<(Missing, usize)>,
}

/// Why the walk stops ahead of the end of the regex.
enum Stop {
    Missing(Missing, usize),
    /// A shape the walk does not know.
    Unknown,
}

/// What the brackets of the level that is walked are.
#[derive(Clone, Copy)]
enum Level {
    Regex,
    Group(char, usize),
    Assertion(usize),
}

/// How deep groups are followed.
const MAX_DEPTH: usize = 100;

struct Walk<'a> {
    text: &'a str,
    delimiter: char,
    sorrows: Vec<(Sorrow, usize)>,
}

/// The report for the regex at `start` of `text`, which goes up to the end of
/// the source.
/// `None` for a regex the walk does not know, or finds nothing wrong with.
// Cost: O(n), n = length of `text`.
pub(super) fn report(text: &str, start: usize, delimiter: char) -> Option<Report> {
    let mut walk = Walk {
        text,
        delimiter,
        sorrows: Vec::new(),
    };
    let panic = match walk.level(start, Level::Regex, 0) {
        Ok(_) if walk.sorrows.is_empty() => return None,
        Ok(_) => None,
        Err(Stop::Missing(missing, at)) => Some((missing, at)),
        Err(Stop::Unknown) => return None,
    };
    Some(Report {
        sorrows: walk.sorrows,
        panic,
    })
}

/// Whether `c` is part of a word.
// Cost: O(1).
fn is_word(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

impl Walk<'_> {
    // Cost: O(1).
    fn at(&self, at: usize) -> Option<char> {
        self.text[at..].chars().next()
    }

    // Cost: O(1).
    fn looking_at(&self, at: usize, what: &str) -> bool {
        self.text[at..].starts_with(what)
    }

    /// The first byte from `at` on that is not white space.
    // Cost: O(w), w = length of the white space.
    fn blank(&self, at: usize) -> usize {
        self.text.len() - self.text[at..].trim_start().len()
    }

    /// The end of the word at `at`, `at` itself when there is none.
    // Cost: O(w), w = length of the word.
    fn word(&self, at: usize) -> usize {
        let rest = &self.text[at..];
        at + rest.find(|c| !is_word(c)).unwrap_or(rest.len())
    }

    /// The end of the identifier at `at`, with its `-`, `'` and `::`.
    // Cost: O(w), w = length of the identifier.
    fn name(&self, at: usize) -> usize {
        let mut end = self.word(at);
        while end > at {
            let next = match () {
                () if self.looking_at(end, "::") => end + 2,
                () if self.looking_at(end, "-") || self.looking_at(end, "'") => end + 1,
                () => break,
            };
            if !self.at(next).is_some_and(|c| c.is_alphabetic() || c == '_') {
                break;
            }
            end = self.word(next);
        }
        end
    }

    /// Walks the level that starts at `start` up to its closing bracket, and
    /// answers where that is.
    // Cost: O(n), n = length of the level.
    fn level(&mut self, start: usize, level: Level, depth: usize) -> Result<usize, Stop> {
        if depth > MAX_DEPTH {
            return Err(Stop::Unknown);
        }
        let missing = |at| {
            let missing = match level {
                Level::Regex => Missing::Delimiter,
                Level::Group(open, start) => Missing::Group(open, start),
                Level::Assertion(start) => Missing::Assertion(start),
            };
            Err(Stop::Missing(missing, at))
        };
        let mut at = start;
        // The atoms since the last `|` or `&`.
        let mut atoms = 0usize;
        loop {
            at = self.blank(at);
            let Some(c) = self.at(at) else {
                self.sorrows.push((Sorrow::Unterminated, at));
                if atoms == 0 {
                    self.sorrows.push((Sorrow::Unterminated, at));
                }
                return missing(at);
            };
            if c == '#' {
                if self.looking_at(at, "#`") {
                    return Err(Stop::Unknown);
                }
                at += self.text[at..].find('\n').unwrap_or(self.text.len() - at);
                continue;
            }
            if self.closes(level, at, c) {
                if atoms == 0 {
                    self.sorrows.push((Sorrow::Null, at));
                }
                return Ok(at);
            }
            if c == self.delimiter || c == '}' || c == ']' || c == ')' && !self.looking_at(at, ")>")
            {
                if atoms == 0 {
                    self.sorrows.push((Sorrow::Null, at));
                }
                return missing(at);
            }
            if c == '|' || c == '&' {
                at += 1;
                if self.at(at) == Some(c) {
                    at += 1;
                }
                atoms = 0;
                continue;
            }
            let atom = match c {
                '~' if atoms > 0 => self.goal(at + 1, depth)?,
                _ => self.atom(at, c, depth)?,
            };
            match atom {
                Some(end) => {
                    at = self.quantifier(end)?;
                    atoms += 1;
                }
                None => {
                    at = self.unrecognized(at, c, (atoms == 0).then_some(level), start);
                    return match self.at(at) {
                        Some(c) if self.closes(level, at, c) => Ok(at),
                        _ => missing(at),
                    };
                }
            }
        }
    }

    /// Whether the character `c` at `at` is the closing bracket of `level`.
    // Cost: O(1).
    fn closes(&self, level: Level, at: usize, c: char) -> bool {
        match level {
            Level::Regex => c == self.delimiter,
            Level::Group('(', _) => c == ')',
            Level::Group(..) => c == ']',
            Level::Assertion(_) => c == '>' && !self.looking_at(at, ">>"),
        }
    }

    /// Notes that the character `c` at `at` starts nothing, and answers where
    /// the parse goes on. As the `first` atom of the level given it drags the
    /// next character along.
    // Cost: O(1).
    fn unrecognized(&mut self, at: usize, c: char, first: Option<Level>, start: usize) -> usize {
        let next = at + c.len_utf8();
        let Some(level) = first else {
            self.sorrows.push((Sorrow::Metachar(c), start));
            return next;
        };
        self.sorrows.push((Sorrow::Metachar(c), at));
        match self.at(next) {
            Some(c) if is_word(c) => self.sorrows.push((Sorrow::Unterminated, next)),
            None => self.sorrows.push((Sorrow::Unterminated, next)),
            Some(c)
                if c == self.delimiter
                    || matches!(c, ')' | ']' | '}' | '>')
                    || self.closes(level, next, c) => {}
            Some(c) => {
                self.sorrows.push((Sorrow::Metachar(c), start));
                return next + c.len_utf8();
            }
        }
        next
    }

    /// The end of the atom at `at`, which starts with `c`; `None` when nothing
    /// starts there.
    // Cost: O(n), n = length of the atom.
    fn atom(&mut self, at: usize, c: char, depth: usize) -> Result<Option<usize>, Stop> {
        let next = at + c.len_utf8();
        let end = match c {
            '\\' => match self.at(next) {
                None => return Ok(None),
                Some('x' | 'o' | 'c') if self.looking_at(next + 1, "[") => {
                    return self.up_to(next + 1, ']').map(Some).ok_or(Stop::Unknown);
                }
                Some(escaped) => next + escaped.len_utf8(),
            },
            '\'' | '"' => self.quote(at, c)?,
            '\u{2018}' | '\u{201c}' | '\u{ff62}' => return Err(Stop::Unknown),
            '<' if self.looking_at(at, "<<") || self.looking_at(at, "<(") => next + 1,
            // Words: `< a b >`.
            '<' if self.at(next).is_some_and(char::is_whitespace) => {
                return Ok(self.up_to(next, '>'));
            }
            '<' => return self.assertion(at, next, depth),
            '>' if self.looking_at(at, ">>") => next + 1,
            ')' => next + 1,
            '(' | '[' => self.level(next, Level::Group(c, at), depth + 1)? + 1,
            '{' => {
                let end = self.block(at)?;
                // A quantifier of Perl.
                if self.text[next..end - 1]
                    .chars()
                    .all(|c| c.is_ascii_digit() || c == ',')
                {
                    return Err(Stop::Unknown);
                }
                end
            }
            ':' => return self.colon(next),
            '$' | '@' => match self.at(next) {
                Some('$') if c == '$' => next + 1,
                Some('<') if c == '$' => {
                    let Some(end) = self.up_to(next, '>') else {
                        return Err(Stop::Unknown);
                    };
                    let bound = self.blank(end);
                    if self.looking_at(bound, "=") {
                        self.blank(bound + 1)
                    } else {
                        end
                    }
                }
                // `@{[1]}`: no variable, and no contextualizer either.
                Some('{')
                    if c == '@' && !self.at(next + 1).is_some_and(is_raku_identifier_start) =>
                {
                    return Ok(None);
                }
                Some('(' | '{' | '[') => return Err(Stop::Unknown),
                Some(_) => {
                    let end = self.name(self.twigil(next));
                    if c == '@' && end == next {
                        return Err(Stop::Unknown);
                    }
                    end
                }
                None => next,
            },
            '^' if self.looking_at(at, "^^") => next + 1,
            '^' | '.' | '\u{ab}' | '\u{bb}' => next,
            '*' if self.looking_at(at, "**") => return Err(Stop::Unknown),
            '*' | '+' | '?' => {
                let mode = matches!(self.at(next), Some('?' | '!' | ':'));
                let end = next + usize::from(mode);
                return Err(Stop::Missing(Missing::Quantified, end));
            }
            '~' | '%' => return Err(Stop::Unknown),
            _ if is_word(c) => next,
            _ if c.is_ascii() => return Ok(None),
            _ => return Err(Stop::Unknown),
        };
        Ok(Some(end))
    }

    /// The end of the goal and the atom that a `~` ahead of `at` joins; `None`
    /// when one of them is missing.
    // Cost: O(n), n = length of both.
    fn goal(&mut self, at: usize, depth: usize) -> Result<Option<usize>, Stop> {
        let mut at = at;
        for _ in 0..2 {
            at = self.blank(at);
            let first = match self.at(at) {
                Some('|' | '&' | ')' | ']' | '}' | '~') | None => return Ok(None),
                Some(c) if c == self.delimiter => return Ok(None),
                Some(c) => c,
            };
            match self.atom(at, first, depth)? {
                Some(end) => at = self.quantifier(end)?,
                None => return Ok(None),
            }
        }
        Ok(Some(at))
    }

    /// What follows a `:` that starts an atom: a declaration or an adverb.
    // Cost: O(n), n = length of the declaration.
    fn colon(&self, at: usize) -> Result<Option<usize>, Stop> {
        if self.looking_at(at, ":") {
            return Err(Stop::Unknown);
        }
        let word = at + usize::from(self.looking_at(at, "!"));
        let end = self.word(word);
        match &self.text[word..end] {
            "" => Ok(None),
            "my" | "our" | "state" | "constant" | "temp" | "let" => {
                self.up_to(end, ';').map(Some).ok_or(Stop::Unknown)
            }
            _ if self.looking_at(end, "(") => self.up_to(end, ')').map(Some).ok_or(Stop::Unknown),
            _ => Ok(Some(end)),
        }
    }

    /// The end of the quantifier after the atom that ends at `at`; `at` itself
    /// when there is none.
    // Cost: O(n), n = length of the quantifier.
    fn quantifier(&self, at: usize) -> Result<usize, Stop> {
        let start = self.blank(at);
        let end = match self.at(start) {
            Some('*') if self.looking_at(start, "**") => {
                let range = self.blank(start + 2);
                let rest = &self.text[range..];
                let digits = |c: char| c.is_ascii_digit() || matches!(c, '.' | '^' | '*');
                let end = range + rest.find(|c| !digits(c)).unwrap_or(rest.len());
                if end == range {
                    return Err(Stop::Unknown);
                }
                end
            }
            Some('*' | '+' | '?') => start + 1,
            Some('%') => return Err(Stop::Unknown),
            // The atom is not tried again: `a:`.
            Some(':') => {
                let end = start + 1 + usize::from(self.looking_at(start, ":!"));
                return match self.at(end) {
                    Some(':') => Err(Stop::Unknown),
                    Some(c) if is_word(c) => Ok(at),
                    _ => Ok(end),
                };
            }
            _ => return Ok(at),
        };
        let mode = match self.at(end) {
            Some('?' | '!' | ':') => end + 1,
            _ => end,
        };
        let separator = self.blank(mode);
        Ok(match self.at(separator) {
            Some('%') => separator + 1 + usize::from(self.looking_at(separator, "%%")),
            _ => mode,
        })
    }

    /// The end of the assertion that opens at `open`, whose body starts at
    /// `at`; `None` when no assertion starts so.
    // Cost: O(n), n = length of the assertion.
    fn assertion(&mut self, open: usize, at: usize, depth: usize) -> Result<Option<usize>, Stop> {
        if depth > MAX_DEPTH {
            return Err(Stop::Unknown);
        }
        // The `>`, or that it is missing where the body ends.
        let close = |walk: &Self, end: usize| match walk.at(end) {
            Some('>') => Ok(Some(end + 1)),
            _ => Err(Stop::Missing(Missing::Assertion(open), end)),
        };
        match self.at(at) {
            Some('.' | '?' | '!') => self.assertion(open, at + 1, depth + 1),
            Some('{') => {
                let end = self.block(at)?;
                close(self, end)
            }
            Some('$' | '@' | '&') => {
                let start = self.twigil(at + 1);
                let end = self.name(start);
                match self.at(end) {
                    _ if end == start && self.looking_at(at, "$") => Err(Stop::Unknown),
                    Some('(' | '[' | '<' | '{' | '.' | ':') => Err(Stop::Unknown),
                    _ => close(self, end),
                }
            }
            Some(':') if self.looking_at(at, "::") => {
                let end = self.name(at + 2);
                close(self, end)
            }
            Some('+' | '-' | '[' | ':') => self.character_class(open, at),
            Some(c) if c.is_alphabetic() || c == '_' => {
                let end = self.name(at);
                match self.at(end) {
                    Some('=') => match self.assertion(open, end + 1, depth + 1)? {
                        None => close(self, end),
                        after => Ok(after),
                    },
                    Some('(') => self.arguments(open, end),
                    Some(':') => self.colon_arguments(open, end),
                    Some(c) if c.is_whitespace() => {
                        let start = self.blank(end);
                        let end = self.level(start, Level::Assertion(open), depth + 1)?;
                        Ok(Some(end + 1))
                    }
                    _ => close(self, end),
                }
            }
            Some('~') if self.looking_at(at, "~~") => Err(Stop::Unknown),
            // `<|w>`, the boundary of a word.
            Some('|') if self.word(at + 1) > at + 1 => close(self, self.word(at + 1)),
            _ => Ok(None),
        }
    }

    /// Stops at the first quote of the code from `at` on when it has no end.
    // Cost: O(n), n = length of the text.
    fn open_quote(&self, at: usize) -> Result<(), Stop> {
        match self.text[at..].find(['"', '\'']) {
            Some(length) => {
                let quote = self.at(at + length).unwrap_or('"');
                self.quote(at + length, quote).map(|_| ())
            }
            None => Ok(()),
        }
    }

    /// `(...)` after the name of an assertion, which ends at `name`.
    // Cost: O(n), n = length of the arguments.
    fn arguments(&self, open: usize, name: usize) -> Result<Option<usize>, Stop> {
        let inner = name + 1;
        self.open_quote(inner)?;
        let rest = &self.text[inner..];
        if let Some(length) = rest.find(')') {
            let end = inner + length + 1;
            return match self.at(end) {
                _ if !is_plain_code(&rest[..length]) => Err(Stop::Unknown),
                Some('>') => Ok(Some(end + 1)),
                _ => Err(Stop::Missing(Missing::Assertion(open), end)),
            };
        }
        match self.code_up_to_the_end(rest) {
            Some(_) if rest.trim().is_empty() => Err(Stop::Missing(Missing::Assertion(open), name)),
            Some(true) => Err(Stop::Missing(Missing::Term, self.text.len())),
            _ => Err(Stop::Unknown),
        }
    }

    /// `: ...` after the name of an assertion, which ends at `name`.
    // Cost: O(n), n = length of the arguments.
    fn colon_arguments(&self, open: usize, name: usize) -> Result<Option<usize>, Stop> {
        self.open_quote(name + 1)?;
        let rest = &self.text[name + 1..];
        if let Some(length) = rest.find('>') {
            return match is_plain_code(&rest[..length]) {
                true => Ok(Some(name + 1 + length + 1)),
                false => Err(Stop::Unknown),
            };
        }
        match self.code_up_to_the_end(rest) {
            Some(true) => Err(Stop::Missing(Missing::Term, self.text.len())),
            Some(false) => Err(Stop::Missing(Missing::Assertion(open), self.text.len())),
            None => Err(Stop::Unknown),
        }
    }

    /// The end of the block of code that opens at `open`.
    // Cost: O(n), n = length of the block.
    fn block(&self, open: usize) -> Result<usize, Stop> {
        let mut depth = 0usize;
        let mut chars = self.text[open..].char_indices();
        while let Some((at, c)) = chars.next() {
            match c {
                '\\' => {
                    chars.next();
                }
                '#' => return Err(Stop::Unknown),
                '\'' | '"' => {
                    let end = self.quote(open + at, c)?;
                    while chars.offset() + open < end {
                        chars.next();
                    }
                }
                '{' => depth += 1,
                '}' => {
                    depth -= 1;
                    if depth == 0 {
                        return Ok(open + at + 1);
                    }
                }
                _ => {}
            }
        }
        match self.code_up_to_the_end(&self.text[open + 1..]) {
            Some(true) => Err(Stop::Missing(Missing::Term, self.text.len())),
            Some(false) => Err(Stop::Missing(Missing::Block, self.text.len())),
            None => Err(Stop::Unknown),
        }
    }

    /// Whether the code `rest`, which runs up to the end of the source, ends in
    /// the closing `/` of the regex, which divides there. `None` for code the
    /// walk does not know.
    // Cost: O(n), n = length of `rest`.
    fn code_up_to_the_end(&self, rest: &str) -> Option<bool> {
        let code = rest.trim_end();
        match code.strip_suffix('/') {
            Some(code) if self.delimiter == '/' && !code.trim().is_empty() => {
                is_plain_code(code).then_some(true)
            }
            _ => is_plain_code(code).then_some(false),
        }
    }

    /// The end of the quote `quote` that opens at `open`.
    // Cost: O(n), n = length of the quote.
    fn quote(&self, open: usize, quote: char) -> Result<usize, Stop> {
        let mut chars = self.text[open + 1..].char_indices();
        while let Some((at, c)) = chars.next() {
            if c == '\\' {
                chars.next();
            } else if c == quote {
                return Ok(open + 1 + at + 1);
            }
        }
        Err(Stop::Missing(Missing::Quote(quote, open), self.text.len()))
    }

    /// The byte behind the first `end` from `at` on.
    // Cost: O(n), n = the distance.
    fn up_to(&self, at: usize, end: char) -> Option<usize> {
        self.text[at..]
            .find(end)
            .map(|length| at + length + end.len_utf8())
    }

    /// Where the name of the variable goes on whose sigil ends at `at`.
    // Cost: O(1).
    fn twigil(&self, at: usize) -> usize {
        let twigil = matches!(self.at(at), Some('!' | '.' | '*' | '?' | '^'));
        match self.at(at + usize::from(twigil)) {
            Some(c) if twigil && (c.is_alphabetic() || c == '_') => at + 1,
            _ => at,
        }
    }

    /// The end of the character class that starts at `at` in the assertion
    /// opened at `open`; `None` when its first part is none.
    // Cost: O(n), n = length of the class.
    fn character_class(&self, open: usize, at: usize) -> Result<Option<usize>, Stop> {
        // Where the last part ends.
        let mut end = None;
        let mut at = at;
        loop {
            if matches!(self.at(at), Some('+' | '-')) {
                at = self.blank(at + 1);
            }
            let part = match self.at(at) {
                Some('[') => self.bracketed(at),
                Some(':') => {
                    let name = at + 1 + usize::from(self.looking_at(at, ":!"));
                    let end = self.name(name);
                    if matches!(self.at(end), Some('<' | '(')) {
                        return Err(Stop::Unknown);
                    }
                    (end > name).then_some(end)
                }
                _ => {
                    let end = self.name(at);
                    (end > at).then_some(end)
                }
            };
            let missing = |at| Err(Stop::Missing(Missing::Assertion(open), at));
            match (part, end) {
                (None, None) => return Ok(None),
                (None, Some(end)) => return missing(end),
                (Some(part), _) => {
                    end = Some(part);
                    at = self.blank(part);
                    match self.at(at) {
                        Some('+' | '-') => {}
                        Some('>') => return Ok(Some(at + 1)),
                        Some('&' | '|' | '^') => return Err(Stop::Unknown),
                        _ => return missing(part),
                    }
                }
            }
        }
    }

    /// The end of the `[...]` of a character class that opens at `open`.
    // Cost: O(n), n = length of the brackets.
    fn bracketed(&self, open: usize) -> Option<usize> {
        let mut chars = self.text[open + 1..].char_indices();
        while let Some((at, c)) = chars.next() {
            match c {
                '\\' => {
                    let (_, escaped) = chars.next()?;
                    if matches!(escaped, 'c' | 'x' | 'o') && chars.as_str().starts_with('[') {
                        chars.find(|&(_, c)| c == ']')?;
                    }
                }
                ']' => return Some(open + 1 + at + 1),
                _ => {}
            }
        }
        None
    }
}

/// Whether `code` is made of names, numbers, variables and commas only, so
/// that its end is where it seems to be.
// Cost: O(n), n = length of `code`.
fn is_plain_code(code: &str) -> bool {
    code.chars()
        .all(|c| is_word(c) || matches!(c, ' ' | ',' | '$' | '@' | '.' | '-'))
}
