use super::regex_parse::*;
use super::regex_parse_charclass_alts::CharClassAltTally;
use super::regex_parser::RegexParser;
use super::*;
use unicode_normalization::UnicodeNormalization;

thread_local! {
    /// Whether the class range being read starts / ends at a surrogate code
    /// point (`<[\x[D800] .. \x[DBFF]]>`). A surrogate is no character, so each
    /// end is clamped to the nearest scalar value outside the block; a range
    /// whose two ends are both surrogates names no scalar value at all and is
    /// empty, as rakudo accepts it.
    static RANGE_START_SURROGATE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    static RANGE_END_SURROGATE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// `pkg::name` keys of the tokens [`Interpreter::token_class_fold`] is
    /// currently folding, to cut self-referential class folds.
    static FOLDING_TOKENS: std::cell::RefCell<std::collections::HashSet<crate::symbol::Symbol>> =
        std::cell::RefCell::new(std::collections::HashSet::new());
}

/// Result of statically folding a grammar token referenced in an enumerated
/// char class (see `token_class_fold`).
enum TokenClassFold {
    /// Every candidate matches exactly one char: fold to plain class items.
    Chars(Vec<ClassItem>),
    /// Candidates are closed but multi-char: inline as alternation branches.
    Inline(Vec<RegexPattern>),
}

impl RegexParser<'_> {
    pub fn parse_raku_char_class(&self, inner: &str, negated: bool) -> Option<CharClass> {
        self.parse_raku_char_class_tallied(inner, negated, &mut CharClassAltTally::default())
    }

    /// [`RegexParser::parse_raku_char_class`], also recording in `tally` how
    /// many alternatives Rakudo would compile the enumeration into (see
    /// `regex_parse_charclass_alts`).
    pub fn parse_raku_char_class_tallied(
        &self,
        inner: &str,
        negated: bool,
        tally: &mut CharClassAltTally,
    ) -> Option<CharClass> {
        // Parse Raku-style character class: a..z, \n, \t, \c[NAME], \x[HEX], etc.
        let mut items = Vec::new();
        let mut chars = inner.chars().peekable();
        // Track whether all items are from negated escapes (\C, \X)
        let mut all_negated_escapes = true;
        let mut has_items = false;
        while let Some(c) = chars.next() {
            if c == ' ' {
                // Raku regex ignores spaces in char classes
                continue;
            }
            if c == '\\' {
                let esc = chars.next()?;
                // Determine what this escape produces: either a ClassItem (for class
                // escapes like \d, \w) or a simple char (for \n, \t, \[, etc.)
                enum EscResult {
                    Char(char),
                    NegChar(char), // char from \X[HEX] — negated escape
                    Item(ClassItem),
                    Multi, // handled inline (e.g. \c[NAME,NAME])
                }
                let esc_result = match esc {
                    'n' => EscResult::Char('\n'),
                    't' => EscResult::Char('\t'),
                    'r' => EscResult::Char('\r'),
                    'e' => EscResult::Char('\u{001B}'), // escape (ESC)
                    'f' => EscResult::Char('\u{000C}'),
                    // The upper case of a class letter is its negation (#11444).
                    'T' => EscResult::NegChar('\t'),
                    'R' => EscResult::NegChar('\r'),
                    'E' => EscResult::NegChar('\u{001B}'),
                    'F' => EscResult::NegChar('\u{000C}'),
                    'b' => EscResult::Char('\u{0008}'), // backspace
                    'B' => EscResult::NegChar('\u{0008}'), // not backspace
                    '0' => EscResult::Char('\0'),
                    'd' => EscResult::Item(ClassItem::Digit),
                    'D' => EscResult::Item(ClassItem::NegDigit),
                    'w' => EscResult::Item(ClassItem::Word),
                    'W' => EscResult::Item(ClassItem::NegWord),
                    's' => EscResult::Item(ClassItem::Space),
                    'S' => EscResult::Item(ClassItem::NegSpace),
                    'h' => EscResult::Item(ClassItem::HorizSpace),
                    'H' => EscResult::Item(ClassItem::NegHorizSpace),
                    'v' => EscResult::Item(ClassItem::VertSpace),
                    'V' => EscResult::Item(ClassItem::NegVertSpace),
                    'N' => EscResult::Item(ClassItem::NotNewline),
                    'c' | 'C' => {
                        let is_neg = esc == 'C';
                        if chars.peek() == Some(&'[') {
                            chars.next();
                            let mut cname = String::new();
                            let mut bracket_depth = 1;
                            while let Some(&ch) = chars.peek() {
                                if ch == '[' {
                                    bracket_depth += 1;
                                    cname.push(ch);
                                    chars.next();
                                } else if ch == ']' {
                                    bracket_depth -= 1;
                                    if bracket_depth == 0 {
                                        chars.next();
                                        break;
                                    }
                                    cname.push(ch);
                                    chars.next();
                                } else {
                                    cname.push(ch);
                                    chars.next();
                                }
                            }
                            // A single `\c[...]` codepoint is one character, so it
                            // can start a range (`<[\c[0x20]..\c[0x5B]]>`).
                            if !cname.contains(',')
                                && let Some(ch) = Self::class_c_name_char(cname.trim())
                            {
                                if is_neg {
                                    EscResult::NegChar(ch)
                                } else {
                                    EscResult::Char(ch)
                                }
                            } else {
                                for part in cname.split(',') {
                                    let part = part.trim();
                                    if let Some(ch) = Self::class_c_name_char(part) {
                                        items.push(ClassItem::Char(ch));
                                    }
                                }
                                if !is_neg {
                                    all_negated_escapes = false;
                                    tally.plain();
                                } else {
                                    tally.separate();
                                }
                                EscResult::Multi
                            }
                        } else if chars.peek().is_some_and(|c| c.is_ascii_digit()) {
                            // \c32 — decimal codepoint
                            let mut num_str = String::new();
                            while chars.peek().is_some_and(|c| c.is_ascii_digit()) {
                                num_str.push(chars.next().unwrap());
                            }
                            if let Ok(cp) = num_str.parse::<u32>() {
                                if let Some(ch) = char::from_u32(cp) {
                                    if is_neg {
                                        EscResult::NegChar(ch)
                                    } else {
                                        EscResult::Char(ch)
                                    }
                                } else {
                                    EscResult::Char(esc)
                                }
                            } else {
                                EscResult::Char(esc)
                            }
                        } else {
                            EscResult::Char(esc)
                        }
                    }
                    'x' | 'X' => {
                        let is_neg = esc == 'X';
                        if chars.peek() == Some(&'[') {
                            chars.next();
                            let mut hex = String::new();
                            while let Some(&ch) = chars.peek() {
                                if ch == ']' {
                                    chars.next();
                                    break;
                                }
                                hex.push(ch);
                                chars.next();
                            }
                            let result = u32::from_str_radix(&hex, 16)
                                .ok()
                                .and_then(char::from_u32)
                                .or_else(|| {
                                    (!is_neg && Self::peek_dotdot(&chars))
                                        .then(|| range_start_surrogate(&hex))
                                        .flatten()
                                });
                            if !is_neg {
                                all_negated_escapes = false;
                            }
                            if let Some(ch) = result {
                                if is_neg {
                                    EscResult::NegChar(ch)
                                } else {
                                    EscResult::Char(ch)
                                }
                            } else {
                                EscResult::Multi // couldn't parse, skip
                            }
                        } else if chars.peek().is_some_and(|c| c.is_ascii_hexdigit()) {
                            let mut hex = String::new();
                            while chars.peek().is_some_and(|c| c.is_ascii_hexdigit()) {
                                hex.push(chars.next().unwrap());
                            }
                            if !is_neg {
                                all_negated_escapes = false;
                            }
                            if let Some(ch) = u32::from_str_radix(&hex, 16)
                                .ok()
                                .and_then(char::from_u32)
                                .or_else(|| {
                                    (!is_neg && Self::peek_dotdot(&chars))
                                        .then(|| range_start_surrogate(&hex))
                                        .flatten()
                                })
                            {
                                if is_neg {
                                    EscResult::NegChar(ch)
                                } else {
                                    EscResult::Char(ch)
                                }
                            } else {
                                EscResult::Multi
                            }
                        } else {
                            EscResult::Char(esc)
                        }
                    }
                    'o' => {
                        if chars.peek() == Some(&'[') {
                            chars.next();
                            let mut oct = String::new();
                            while let Some(&ch) = chars.peek() {
                                if ch == ']' {
                                    chars.next();
                                    break;
                                }
                                oct.push(ch);
                                chars.next();
                            }
                            all_negated_escapes = false;
                            if let Some(ch) =
                                u32::from_str_radix(&oct, 8).ok().and_then(char::from_u32)
                            {
                                EscResult::Char(ch)
                            } else {
                                EscResult::Multi
                            }
                        } else if chars.peek().is_some_and(|c| c.is_ascii_digit()) {
                            let mut oct = String::new();
                            while chars.peek().is_some_and(|c| c.is_ascii_digit()) {
                                if let Some(c) = chars.next() {
                                    oct.push(c);
                                }
                            }
                            all_negated_escapes = false;
                            if let Some(ch) =
                                u32::from_str_radix(&oct, 8).ok().and_then(char::from_u32)
                            {
                                EscResult::Char(ch)
                            } else {
                                EscResult::Multi
                            }
                        } else {
                            EscResult::Char('o')
                        }
                    }
                    other => EscResult::Char(other),
                };
                match esc_result {
                    EscResult::Char(ch) => {
                        // Check for '..' range with this char as start
                        if Self::peek_dotdot(&chars) {
                            // Skip spaces before '..'
                            while chars.peek() == Some(&' ') {
                                chars.next();
                            }
                            chars.next(); // consume first '.'
                            chars.next(); // consume second '.'
                            while chars.peek() == Some(&' ') {
                                chars.next();
                            }
                            let end = Self::read_cc_char(&mut chars).unwrap_or(ch);
                            if take_empty_surrogate_range() {
                                tally.separate();
                                continue;
                            }
                            if end < ch {
                                PENDING_REGEX_ERROR.with(|e| {
                                    *e.borrow_mut() = Some(RuntimeError::new(format!(
                                        "Illegal reversed character range in regex: {}..{}",
                                        ch, end
                                    )));
                                });
                                return None;
                            }
                            items.push(ClassItem::Range(ch, end));
                            tally.separate();
                        } else {
                            if esc == 'n' {
                                // `\n` in a class is CCLASS_NEWLINE, as it is
                                // outside one (ADR-0118 §2.5). Preserve its
                                // meaning separately from raw LF values: on a
                                // CRLF grapheme, `\n` matches the pair while
                                // `\x[0A]` and ranges still name codepoints.
                                items.push(ClassItem::Newline);
                                tally.separate();
                            } else {
                                items.push(ClassItem::Char(ch));
                                tally.plain();
                            }
                        }
                        all_negated_escapes = false;
                        has_items = true;
                    }
                    EscResult::NegChar(ch) => {
                        // From \X[HEX] — the char itself, but the negation is tracked
                        // via all_negated_escapes (which stays true for \X)
                        items.push(ClassItem::Char(ch));
                        tally.separate();
                        // Don't set all_negated_escapes = false — it stays true
                        has_items = true;
                    }
                    EscResult::Item(item) => {
                        tally.escape_item(&item);
                        items.push(item);
                        all_negated_escapes = false;
                        has_items = true;
                    }
                    EscResult::Multi => {
                        // Already handled inline
                        has_items = true;
                    }
                }
            } else if chars
                .peek()
                .is_some_and(|ch| unicode_normalization::char::is_combining_mark(*ch))
            {
                // An NFG synthetic (base char + combining marks) is a legal
                // class ENTRY -- `<[क्ष]>` matches that grapheme -- and only an
                // illegal range ENDPOINT. This used to reject both.
                //
                // The cluster is NOT segmented here: the base and its marks go
                // in as ordinary `Char` items and `compose_char_class_items`
                // groups them with the one real rule (`grapheme_end`). Doing it
                // here would need a second copy of that rule, and a
                // hand-rolled base-plus-marks loop gets `क` + `्` + `ष` wrong --
                // UAX #29 GB9c joins the consonant after an Indic virama, so
                // the cluster does not end at the mark.
                let mut lookahead = c.to_string();
                while chars
                    .peek()
                    .is_some_and(|ch| unicode_normalization::char::is_combining_mark(*ch))
                {
                    lookahead.push(chars.next().unwrap());
                }
                if Self::peek_dotdot(&chars) {
                    PENDING_REGEX_ERROR.with(|e| {
                        *e.borrow_mut() = Some(RuntimeError::new(format!(
                            "Cannot use {} as a range endpoint, as it is not a single codepoint",
                            lookahead
                        )));
                    });
                    return None;
                }
                items.extend(lookahead.chars().map(ClassItem::Char));
                tally.plain();
                all_negated_escapes = false;
                has_items = true;
            } else if Self::peek_dotdot(&chars) {
                // Check for '..' range syntax: c..end
                while chars.peek() == Some(&' ') {
                    chars.next();
                } // skip spaces before '..'
                chars.next(); // consume first '.'
                chars.next(); // consume second '.'
                while chars.peek() == Some(&' ') {
                    chars.next();
                }
                let end = Self::read_cc_char(&mut chars).unwrap_or(c);
                if take_empty_surrogate_range() {
                    tally.separate();
                    has_items = true;
                    continue;
                }
                if end < c {
                    PENDING_REGEX_ERROR.with(|e| {
                        *e.borrow_mut() = Some(RuntimeError::new(format!(
                            "Illegal reversed character range in regex: {}..{}",
                            c, end
                        )));
                    });
                    return None;
                }
                items.push(ClassItem::Range(c, end));
                tally.separate();
                all_negated_escapes = false;
                has_items = true;
            } else if c == '-'
                && has_items
                && chars.peek().is_some_and(|&ch| ch != ']' && ch != ' ')
            {
                // Bare '-' between characters in a bracket class is a Perl 5 range syntax error
                PENDING_REGEX_ERROR.with(|e| {
                    *e.borrow_mut() = Some(RuntimeError::new(
                        "Unsupported use of - as character range. In Raku please use: .. for range"
                            .to_string(),
                    ));
                });
                return None;
            } else {
                items.push(ClassItem::Char(c));
                tally.plain();
                all_negated_escapes = false;
                has_items = true;
            }
        }
        // If all items came from negated escapes (\C, \X), flip the negation
        // e.g., <[\C[FF]]> means "everything except FF" = negated class of {FF}
        let final_negated = if has_items && all_negated_escapes {
            !negated
        } else {
            negated
        };
        Some(CharClass {
            items: Self::compose_char_class_items(items),
            negated: final_negated,
        })
    }

    /// A lone codepoint whose NFC spelling is several codepoints (U+2ADC
    /// normalises to U+2ADD U+0338: a composition exclusion) names the NFG
    /// grapheme it expands to, which is what the subject string holds.
    // Cost: O(1), the NFC of one codepoint is bounded.
    fn single_char_item(ch: char) -> ClassItem {
        if ch.is_ascii() {
            return ClassItem::Char(ch);
        }
        let normalized: String = std::iter::once(ch).nfc().collect();
        if normalized.chars().nth(1).is_some() {
            ClassItem::Grapheme(normalized.into_boxed_str())
        } else {
            ClassItem::Char(ch)
        }
    }

    /// Raku character classes enumerate graphemes, rather than independent
    /// codepoints. In particular, `[ a \x[308] ]` denotes the single NFG entry
    /// `ä`, so it must not also admit the bare `a`. The parser already keeps
    /// escaped combining marks as ordinary `Char` items; compose adjacent
    /// exact entries here before the class is lowered to a matcher atom.
    /// Group each run of adjacent `Char` items into the graphemes they spell.
    ///
    /// A class matches a whole grapheme, so a cluster has to reach the matcher
    /// as ONE item: left as separate codepoints it could only ever match by
    /// starting inside itself, which is not a position any atom may start at.
    /// NFC collapses most base-plus-mark sequences to a single `char`; the rest
    /// become [`ClassItem::Grapheme`].
    ///
    /// Segmentation is `grapheme_end`, the same rule the matcher uses -- not a
    /// base-plus-combining-marks loop, which gets `क` + `्` + `ष` wrong (UAX #29
    /// GB9c joins the consonant that follows an Indic virama, so that is one
    /// grapheme, not a cluster plus a stray consonant).
    fn compose_char_class_items(items: Vec<ClassItem>) -> Vec<ClassItem> {
        let mut composed = Vec::with_capacity(items.len());
        let mut index = 0;
        while index < items.len() {
            if !matches!(items[index], ClassItem::Char(_)) {
                composed.push(items[index].clone());
                index += 1;
                continue;
            }
            // The run of consecutive `Char` items this grapheme may draw from.
            let run_end = items[index..]
                .iter()
                .position(|it| !matches!(it, ClassItem::Char(_)))
                .map_or(items.len(), |off| index + off);
            // `filter_map` rather than a `map` with an `unreachable!`: the run is
            // `Char`-only by construction, so nothing is dropped, and the total
            // spelling keeps this off the never-panic ratchet (#8186).
            let run: Vec<char> = items[index..run_end]
                .iter()
                .filter_map(|it| match it {
                    ClassItem::Char(ch) => Some(*ch),
                    _ => None,
                })
                .collect();
            let mut at = 0usize;
            while at < run.len() {
                // Adjacent class entries are separate ALTERNATIVES, not one
                // grapheme: `<[ \x[D]\x[A] \x[A] ]>` holds `\r\n` and `\n` as
                // two entries, and `"\r"` matches the first of them even though
                // `grapheme_end` would happily join the two codepoints
                // (`roast/S05-modifier/ignoremark.t` test 60 is exactly that).
                //
                // So a cluster starts only where the NEXT codepoint is a
                // combining mark -- something that cannot stand as an entry of
                // its own. From there the real segmentation takes over, which is
                // what pulls in the consonant after an Indic virama.
                let starts_cluster = run
                    .get(at + 1)
                    .is_some_and(|next| unicode_normalization::char::is_combining_mark(*next));
                let end = if starts_cluster {
                    crate::regex_syntax::grapheme::grapheme_end(&run, at)
                } else {
                    at + 1
                };
                if end == at + 1 {
                    composed.push(Self::single_char_item(run[at]));
                } else {
                    let normalized: String = run[at..end].iter().copied().nfc().collect();
                    let mut it = normalized.chars();
                    match (it.next(), it.next()) {
                        (Some(ch), None) => composed.push(ClassItem::Char(ch)),
                        _ => composed.push(ClassItem::Grapheme(normalized.into_boxed_str())),
                    }
                }
                at = end;
            }
            index = run_end;
        }
        composed
    }

    /// Parse bracket character class expressions like `[a..z]-[aeiou]` or `+[a..z]-[aeiou]-[y]`.
    /// These contain one or more `[...]` parts separated by `+` or `-` operators.
    /// Returns a simple `CharClass` for single parts, or `CompositeClass` for subtraction/union.
    pub fn parse_bracket_char_class(&self, input: &str) -> Option<RegexAtom> {
        // Split input into parts: each part is (+/-) followed by [content]
        let mut positive_items: Vec<ClassItem> = Vec::new();
        let mut negative_items: Vec<ClassItem> = Vec::new();
        // A class that *starts* with a negated part (`-[\s] + [x]`) begins from
        // every character minus that part, so a later `+` part is a union with
        // that complement rather than a filter on it. `lead_negative_items`
        // holds the negatives written before the first positive part.
        let mut lead_negative_items: Vec<ClassItem> = Vec::new();
        let mut lead_negative = false;
        // `[a] - [b] + [c]` is `([a] - [b]) + [c]`: the class built so far,
        // when a `+` part follows a subtraction, which the later parts unite
        // with (and later subtractions filter).
        let mut united: Option<RegexAtom> = None;
        let mut remaining = input.trim();

        // First part may be just [content] (implicitly positive) or +[content] or -[content]
        let mut first = true;
        let mut parts = 0usize;
        let mut tally = CharClassAltTally::default();
        while !remaining.is_empty() {
            let adding;
            if remaining.starts_with('+') {
                adding = true;
                remaining = &remaining[1..];
                // Skip whitespace and embedded comments between + and [
                remaining = Self::skip_charclass_whitespace_and_comments(remaining);
            } else if remaining.starts_with('-') {
                adding = false;
                lead_negative |= first;
                remaining = &remaining[1..];
                remaining = Self::skip_charclass_whitespace_and_comments(remaining);
            } else if first && remaining.starts_with('[') {
                // Implicit positive for first bare [...]
                adding = true;
            } else {
                break;
            }
            first = false;

            if remaining.starts_with('[') {
                parts += 1;
                // Find the matching ']', handling backslash escapes
                remaining = &remaining[1..]; // skip '['
                let bracket_end = Self::find_bracket_end(remaining);
                let bracket_content = &remaining[..bracket_end];
                remaining = if bracket_end < remaining.len() {
                    &remaining[bracket_end + 1..] // skip ']'
                } else {
                    ""
                };
                // Skip whitespace after ']'
                remaining = Self::skip_charclass_whitespace_and_comments(remaining);
                // Parse the bracket content as a char class
                if let Some(class) =
                    self.parse_raku_char_class_tallied(bracket_content, false, &mut tally)
                {
                    // If the class itself is negated (e.g. due to \C/\X escapes),
                    // swap the positive/negative assignment
                    let effective_adding = if class.negated { !adding } else { adding };
                    if effective_adding
                        && !negative_items.is_empty()
                        && (!positive_items.is_empty() || united.is_some())
                    {
                        let added = std::mem::take(&mut positive_items);
                        let rest = std::mem::take(&mut negative_items);
                        united = Some(match united.take() {
                            Some(prefix) => Self::union_alternation(prefix, added, rest),
                            None if !lead_negative_items.is_empty() => {
                                Self::union_with_negated_lead(
                                    std::mem::take(&mut lead_negative_items),
                                    added,
                                    rest,
                                )
                            }
                            None => Self::union_alternation(
                                RegexAtom::CharClass(CharClass {
                                    items: added,
                                    negated: false,
                                }),
                                Vec::new(),
                                rest,
                            ),
                        });
                        positive_items.extend(class.items);
                    } else if effective_adding {
                        positive_items.extend(class.items);
                    } else if lead_negative && positive_items.is_empty() && united.is_none() {
                        lead_negative_items.extend(class.items);
                    } else {
                        negative_items.extend(class.items);
                    }
                }
            } else {
                break;
            }
        }

        if let Some(prefix) = united {
            return Some(Self::union_alternation(
                prefix,
                positive_items,
                negative_items,
            ));
        }
        if lead_negative && !positive_items.is_empty() && !lead_negative_items.is_empty() {
            return Some(Self::union_with_negated_lead(
                lead_negative_items,
                positive_items,
                negative_items,
            ));
        }
        negative_items.splice(0..0, lead_negative_items);

        if positive_items.is_empty() && negative_items.is_empty() {
            // <[]> or <-[]> — empty bracket class: always fails (matches no character)
            return Some(RegexAtom::CharClass(CharClass {
                items: vec![],
                negated: false,
            }));
        }

        if negative_items.is_empty() {
            // Simple character class with no subtraction
            Some(RegexAtom::CharClass(CharClass {
                items: positive_items,
                negated: false,
            }))
        } else if positive_items.is_empty() && parts <= 1 && tally.negation_terminates_ltm() {
            // A negated single-part class Rakudo compiles into several
            // alternatives (`<-[Z \n]>`, `<-[a..c x]>`) becomes "`.` unless one
            // of them matches" -- the same shape as a subtraction from any
            // character, and like one it is a fate in Rakudo's NFA. The
            // `CompositeClass` with an empty `positive` matches exactly what
            // the negated `CharClass` would, and `ltm_atom_mode` terminates
            // the declarative prefix on it (issue #9053).
            Some(RegexAtom::CompositeClass {
                positive: Vec::new(),
                negative: negative_items,
            })
        } else if positive_items.is_empty() && parts <= 1 {
            // Purely negated single-part class: <-[aeiou]> = match anything NOT
            // in [aeiou]. Kept as a plain `CharClass` because that is what it
            // is: no set *subtraction* was written, and Rakudo compiles it to
            // one negated NFA edge.
            Some(RegexAtom::CharClass(CharClass {
                items: negative_items,
                negated: true,
            }))
        } else if positive_items.is_empty() {
            // A multi-part all-negative class (`<-[;] - [q]>`) is a genuine set
            // subtraction even though its result collapses to the same character
            // set as `<-[;q]>`. Keep it as a `CompositeClass` (empty `positive`
            // means "any character" to the matcher) so the distinction survives:
            // Rakudo's NFA cannot encode a subtraction as one edge, so such a
            // class terminates the declarative LTM prefix while the plain
            // negated form participates (ADR-0046 Slice 4; see `ltm_atom_mode`).
            Some(RegexAtom::CompositeClass {
                positive: Vec::new(),
                negative: negative_items,
            })
        } else {
            Some(RegexAtom::CompositeClass {
                positive: positive_items,
                negative: negative_items,
            })
        }
    }

    /// Find the position of the closing ']' in a bracket character class,
    /// handling backslash escapes so that `\]` doesn't end the class,
    /// and `\c[...]`, `\x[...]`, `\C[...]`, `\X[...]`, `\o[...]` nested brackets.
    fn find_bracket_end(s: &str) -> usize {
        let mut chars = s.chars().peekable();
        let mut pos = 0;
        while let Some(c) = chars.next() {
            if c == '\\' {
                pos += c.len_utf8();
                // Skip the escaped character
                if let Some(esc) = chars.next() {
                    pos += esc.len_utf8();
                    // Handle \c[...], \C[...], \x[...], \X[...], \o[...] nested brackets
                    if matches!(esc, 'c' | 'C' | 'x' | 'X' | 'o') && chars.peek() == Some(&'[') {
                        let bracket = chars.next().unwrap();
                        pos += bracket.len_utf8();
                        let mut depth = 1;
                        for ch in chars.by_ref() {
                            pos += ch.len_utf8();
                            if ch == '[' {
                                depth += 1;
                            } else if ch == ']' {
                                depth -= 1;
                                if depth == 0 {
                                    break;
                                }
                            }
                        }
                    }
                }
            } else if c == ']' {
                return pos;
            } else {
                pos += c.len_utf8();
            }
        }
        s.len()
    }

    /// Skip whitespace and embedded comments (#`[...]) in character class expressions.
    fn skip_charclass_whitespace_and_comments(s: &str) -> &str {
        let mut remaining = s;
        loop {
            let before = remaining;
            remaining = remaining.trim_start();
            // Handle embedded comments: #`[...]
            if remaining.starts_with("#`[") {
                let mut depth = 0;
                let mut chars = remaining.chars();
                let mut count = 0;
                for ch in chars.by_ref() {
                    count += ch.len_utf8();
                    if ch == '[' {
                        depth += 1;
                    } else if ch == ']' {
                        depth -= 1;
                        if depth == 0 {
                            break;
                        }
                    }
                }
                remaining = &remaining[count..];
            }
            if remaining.len() == before.len() {
                break;
            }
        }
        remaining
    }

    /// Check if the next non-space chars in a peekable iterator are `..` (range syntax).
    fn peek_dotdot(chars: &std::iter::Peekable<std::str::Chars<'_>>) -> bool {
        let mut peek = chars.clone();
        // Skip spaces (insignificant in Raku char classes)
        while peek.peek() == Some(&' ') {
            peek.next();
        }
        peek.next() == Some('.') && peek.peek() == Some(&'.')
    }

    /// One `\c[...]` entry inside a character class: a decimal codepoint
    /// (`\c[93]`), a radix-prefixed one (`\c[0x5D]`) or a character name.
    pub(super) fn class_c_name_char(name: &str) -> Option<char> {
        if !name.is_empty() && name.bytes().all(|b| b.is_ascii_digit()) {
            return name.parse::<u32>().ok().and_then(char::from_u32);
        }
        crate::token_kind::lookup_unicode_char_by_name(name)
    }

    /// Read a single character from a character class, handling escape sequences.
    /// Used for reading range endpoints like the `z` in `a..z` or `\]` in `\[..\]`.
    fn read_cc_char(chars: &mut std::iter::Peekable<std::str::Chars<'_>>) -> Option<char> {
        RANGE_END_SURROGATE.with(|f| f.set(false));
        let ch = chars.next()?;
        if ch == '\\' {
            let esc = chars.next()?;
            match esc {
                'n' => Some('\n'),
                't' => Some('\t'),
                'r' => Some('\r'),
                'e' => Some('\u{001B}'),
                'f' => Some('\u{000C}'),
                'b' => Some('\u{0008}'),
                '0' => Some('\0'),
                'c' => {
                    if chars.peek() == Some(&'[') {
                        chars.next();
                        let mut cname = String::new();
                        while let Some(&c) = chars.peek() {
                            if c == ']' {
                                chars.next();
                                break;
                            }
                            cname.push(c);
                            chars.next();
                        }
                        Self::class_c_name_char(cname.trim())
                    } else if chars.peek().is_some_and(|c| c.is_ascii_digit()) {
                        let mut num_str = String::new();
                        while chars.peek().is_some_and(|c| c.is_ascii_digit()) {
                            num_str.push(chars.next().unwrap());
                        }
                        num_str.parse::<u32>().ok().and_then(char::from_u32)
                    } else {
                        Some(esc)
                    }
                }
                'x' => {
                    if chars.peek() == Some(&'[') {
                        chars.next();
                        let mut hex = String::new();
                        while let Some(&c) = chars.peek() {
                            if c == ']' {
                                chars.next();
                                break;
                            }
                            hex.push(c);
                            chars.next();
                        }
                        range_end_codepoint(&hex)
                    } else if chars.peek().is_some_and(|c| c.is_ascii_hexdigit()) {
                        let mut hex = String::new();
                        while chars.peek().is_some_and(|c| c.is_ascii_hexdigit()) {
                            hex.push(chars.next().unwrap());
                        }
                        range_end_codepoint(&hex)
                    } else {
                        Some(esc)
                    }
                }
                'o' => {
                    if chars.peek() == Some(&'[') {
                        chars.next();
                        let mut oct = String::new();
                        while let Some(&c) = chars.peek() {
                            if c == ']' {
                                chars.next();
                                break;
                            }
                            oct.push(c);
                            chars.next();
                        }
                        u32::from_str_radix(&oct, 8).ok().and_then(char::from_u32)
                    } else if chars.peek().is_some_and(|c| c.is_ascii_digit()) {
                        let mut oct = String::new();
                        while chars.peek().is_some_and(|c| c.is_ascii_digit()) {
                            if let Some(c) = chars.next() {
                                oct.push(c);
                            }
                        }
                        u32::from_str_radix(&oct, 8).ok().and_then(char::from_u32)
                    } else {
                        Some(esc)
                    }
                }
                other => Some(other),
            }
        } else {
            Some(ch)
        }
    }

    /// Parse-time fold of a user grammar token referenced inside an enumerated
    /// char class (`<-restricted +name-sep>`). Without it every such reference
    /// is re-resolved and re-matched *per input character* through a scratch
    /// interpreter (catastrophic: a `token name { <-restricted>+ }` costs
    /// several ms per char). When the token's candidates are all statically
    /// closed patterns, the content is folded into the class at parse time:
    /// single-char candidates become plain `ClassItem`s, multi-char closed
    /// candidates become inline alternation branches. Sound because the parse
    /// cache is keyed by package and invalidated by `TOKEN_DEFS_GEN`.
    fn token_class_fold(&self, name: &str) -> Option<TokenClassFold> {
        let candidates = self.token_class_fold_candidates(name);
        crate::regex_syntax::plan_inputs::record(
            crate::regex_syntax::plan_inputs::PlanQuestion::TokenClassFold(
                name.into(),
                candidates
                    .as_ref()
                    .map(|(_, c)| super::regex_plan_replay::class_fold_digest(c)),
            ),
        );
        let (pkg, candidates) = candidates?;
        // A token whose own pattern names itself inside a class (`regex name
        // { <-x +name> }`) would re-enter this fold without end; decline the
        // inner attempt so the symbolic path handles it.
        let key = crate::qualified::qualified_text(pkg.as_str(), name);
        let entered = FOLDING_TOKENS.with(|f| f.borrow_mut().insert(key));
        if !entered {
            return None;
        }
        // A failed sub-parse may set PENDING_REGEX_ERROR; a fold attempt must
        // never surface an error the symbolic fallback path wouldn't.
        let saved_err = PENDING_REGEX_ERROR.with(|e| e.borrow_mut().take());
        let result = (|| {
            let mut parsed: Vec<RegexPattern> = Vec::new();
            for (pat, _pkg, _owner, _sym) in &candidates {
                match self.parse_regex_uncached(pat, RegexParseMode::Match) {
                    Some(p) if Self::regex_pattern_is_closed(&p) => parsed.push(p),
                    _ => return None,
                }
            }
            let mut items = Vec::new();
            if parsed
                .iter()
                .all(|p| Self::pattern_single_char_items(p, &mut items))
            {
                return Some(TokenClassFold::Chars(items));
            }
            Some(TokenClassFold::Inline(parsed))
        })();
        PENDING_REGEX_ERROR.with(|e| *e.borrow_mut() = saved_err);
        FOLDING_TOKENS.with(|f| f.borrow_mut().remove(&key));
        result
    }

    /// Whether a parsed pattern is fully static ("closed"): matching it needs
    /// no runtime resolution (no subrules, code, backrefs) and produces no
    /// captures — so it can be inlined verbatim where the token was referenced.
    fn regex_pattern_is_closed(p: &RegexPattern) -> bool {
        p.tokens.iter().all(Self::regex_token_is_closed)
    }

    fn regex_token_is_closed(t: &RegexToken) -> bool {
        t.named_capture.is_none()
            && t.secondary_named_capture.is_none()
            && t.hash_capture.is_none()
            && !matches!(t.quant, RegexQuant::RepeatCode(_))
            && t.separator
                .as_ref()
                .is_none_or(|s| Self::regex_pattern_is_closed(&s.pattern))
            && Self::regex_atom_is_closed(&t.atom)
    }

    fn regex_atom_is_closed(a: &RegexAtom) -> bool {
        match a {
            RegexAtom::Literal(_)
            | RegexAtom::LiteralGrapheme(_)
            | RegexAtom::Any
            | RegexAtom::Newline
            | RegexAtom::NotNewline
            | RegexAtom::ZeroWidth
            | RegexAtom::WsRule
            | RegexAtom::StartOfLine
            | RegexAtom::EndOfLine
            | RegexAtom::EndOfString
            | RegexAtom::StartOfString
            | RegexAtom::LeftWordBoundary
            | RegexAtom::RightWordBoundary
            | RegexAtom::WordBoundary { .. }
            | RegexAtom::WithinWord { .. }
            | RegexAtom::UnicodeProp { .. }
            | RegexAtom::UnicodePropAssert { .. }
            | RegexAtom::SameAssertion { .. }
            | RegexAtom::AtPosition(..)
            | RegexAtom::CharClass(_) => true,
            // A CompositeClass item may itself reference a user grammar token
            // (match-time resolution) — only builtin names are closed.
            RegexAtom::CompositeClass { positive, negative } => positive
                .iter()
                .chain(negative.iter())
                .all(|item| match item {
                    ClassItem::NamedBuiltin(n) => Self::is_builtin_char_class_name(n),
                    _ => true,
                }),
            RegexAtom::Group(inner) => Self::regex_pattern_is_closed(inner),
            RegexAtom::Alternation(branches)
            | RegexAtom::SequentialAlternation(branches)
            | RegexAtom::Conjunction(branches) => {
                branches.iter().all(Self::regex_pattern_is_closed)
            }
            RegexAtom::Lookaround { pattern, .. } => Self::regex_pattern_is_closed(pattern),
            // Everything else (subrules, captures, code, backrefs, markers…)
            // needs runtime context or changes capture shape: not closed.
            _ => false,
        }
    }

    pub fn is_builtin_char_class_name(name: &str) -> bool {
        matches!(
            name,
            "alpha"
                | "upper"
                | "lower"
                | "digit"
                | "xdigit"
                | "space"
                | "alnum"
                | "blank"
                | "cntrl"
                | "punct"
                | "graph"
                | "print"
                | "ws"
                | "ident"
        )
    }

    /// If `p` matches exactly one character per match (a literal or a
    /// non-negated char class, possibly behind grouping/alternation), append
    /// its `ClassItem`s to `out` and return true.
    fn pattern_single_char_items(p: &RegexPattern, out: &mut Vec<ClassItem>) -> bool {
        if p.anchor_start || p.anchor_end || p.ignore_case || p.ignore_mark {
            return false;
        }
        if p.tokens.len() != 1 {
            return false;
        }
        let t = &p.tokens[0];
        if !matches!(t.quant, RegexQuant::One)
            || t.named_capture.is_some()
            || t.secondary_named_capture.is_some()
            || t.hash_capture.is_some()
            || t.separator.is_some()
        {
            return false;
        }
        match &t.atom {
            RegexAtom::Literal(c) => {
                out.push(ClassItem::Char(*c));
                true
            }
            RegexAtom::CharClass(class) if !class.negated => {
                out.extend(class.items.iter().cloned());
                true
            }
            // A subtraction-free CompositeClass (e.g. a token whose body is
            // itself a combined class, `token unenc-pchar { <[:@] +unreserved
            // +sub-delims> }`) is a plain union of its items. Only reached for
            // closed patterns, so any NamedBuiltin items are true builtins.
            RegexAtom::CompositeClass { positive, negative } if negative.is_empty() => {
                out.extend(positive.iter().cloned());
                true
            }
            RegexAtom::Group(inner) => Self::pattern_single_char_items(inner, out),
            RegexAtom::Alternation(branches) | RegexAtom::SequentialAlternation(branches) => {
                branches
                    .iter()
                    .all(|b| Self::pattern_single_char_items(b, out))
            }
            _ => false,
        }
    }

    /// Parse combined character class like `+ xdigit - lower` or `+ :HexDigit - :Upper`.
    /// Also handles bracket classes: `+ [a..z] - [aeiou]`.
    // Cost: O(n), n = bytes of `input`.
    pub fn parse_combined_class(&self, input: &str, mode: RegexParseMode) -> Option<RegexAtom> {
        let mut refused = Vec::new();
        let class = self.parse_class_parts(input, mode, &mut refused)?;
        if refused.is_empty() {
            return Some(class);
        }
        // `<-ws>`: a character where the rule does not match.
        let tokens: Vec<RegexToken> = refused
            .into_iter()
            .map(|rule| RegexAtom::Lookaround {
                pattern: RegexPattern::single_token(RegexAtom::Named(format!(".{rule}").into())),
                negated: true,
                is_behind: false,
            })
            .chain(std::iter::once(class))
            .flat_map(|atom| RegexPattern::single_token(atom).tokens.clone())
            .collect();
        Some(RegexAtom::Group(RegexPattern::from_syntax(
            RegexPatternSyntax {
                tokens,
                anchor_start: false,
                anchor_end: false,
                ignore_case: false,
                ignore_mark: false,
                exact_mark: false,
            },
        )))
    }

    /// [`Self::parse_combined_class`] without the rules it takes away
    /// (`-ws`, `-wb`), which are no single character and go to `refused`.
    // Cost: as there.
    fn parse_class_parts(
        &self,
        input: &str,
        mode: RegexParseMode,
        refused: &mut Vec<String>,
    ) -> Option<RegexAtom> {
        let mut positive_items: Vec<ClassItem> = Vec::new();
        let mut negative_items: Vec<ClassItem> = Vec::new();
        // Positive user-defined grammar-token names (e.g. `+name-sep`) that must be
        // matched as whole subrules (they may consume >1 char) rather than as
        // single-char class items. Desugared into an alternation at the end.
        let mut subrule_branches: Vec<String> = Vec::new();
        // Statically-folded token bodies inlined as alternation branches
        // (closed multi-char tokens, e.g. `token name-sep { '::' }`).
        let mut inline_branches: Vec<RegexPattern> = Vec::new();
        // Whether a *negated* item resolves to a user grammar token (`<-restricted>`).
        // A plain negated `CharClass` cannot resolve such a token at match time, so
        // route the class through `CompositeClass` (which does) instead.
        let mut negative_has_grammar_token = false;
        let mut remaining = input.trim();
        // A leading `.` any-character base (`<.-[a]-[b]>`, `<.-:letter-:digit>`)
        // seeds the positive half with the universe; the rest of the expression
        // is the ordinary `+`/`-` part chain.
        if let Some(rest) = remaining.strip_prefix('.')
            && (rest.starts_with('-') || rest.starts_with('+'))
        {
            positive_items.push(ClassItem::Any);
            remaining = rest;
        }
        // A leading bracket class with no sign (`[a..z] +digit`) is an implicit
        // positive first item: the `+`/`-` only separates the subsequent parts.
        let mut implicit_first = remaining.starts_with('[');
        // A class whose FIRST part is negative (`<-:Cc +[\t]>`) starts from
        // every character minus that part, so a later `+` part is a union with
        // that complement, not a filter on it -- the same rule
        // `parse_bracket_char_class` applies to `<-[a] + [b]>`. The negatives
        // written before the first positive part are moved here as they come.
        let lead_negative = remaining.starts_with('-');
        let mut lead_negative_items: Vec<ClassItem> = Vec::new();
        // `<+[\D] -punct +[./]>` is `(\D - punct) + [./]`: Raku evaluates the
        // parts left to right, so a `+` part after a subtraction unites with
        // the class built so far (as `parse_bracket_char_class` does for
        // all-bracket classes), instead of joining the positives that the
        // later subtraction would then filter.
        let mut united: Option<RegexAtom> = None;
        while !remaining.is_empty() {
            if lead_negative && positive_items.is_empty() && united.is_none() {
                lead_negative_items.append(&mut negative_items);
            }
            let adding;
            if implicit_first {
                adding = true;
                implicit_first = false;
            } else if remaining.starts_with('+') {
                adding = true;
                remaining = remaining[1..].trim_start();
            } else if remaining.starts_with('-') {
                adding = false;
                remaining = remaining[1..].trim_start();
            } else {
                break;
            }
            if adding
                && !negative_items.is_empty()
                && (!positive_items.is_empty() || united.is_some())
                && subrule_branches.is_empty()
                && inline_branches.is_empty()
                && !negative_has_grammar_token
            {
                let added = std::mem::take(&mut positive_items);
                let rest = std::mem::take(&mut negative_items);
                united = Some(match united.take() {
                    Some(prefix) => Self::union_alternation(prefix, added, rest),
                    None if !lead_negative_items.is_empty() => Self::union_with_negated_lead(
                        std::mem::take(&mut lead_negative_items),
                        added,
                        rest,
                    ),
                    None => Self::union_alternation(
                        RegexAtom::CompositeClass {
                            positive: added,
                            negative: Vec::new(),
                        },
                        Vec::new(),
                        rest,
                    ),
                });
            }

            // Check if this part is a bracket class [...]
            if remaining.starts_with('[') {
                remaining = &remaining[1..]; // skip '['
                let bracket_end = Self::find_bracket_end(remaining);
                let bracket_content = &remaining[..bracket_end];
                remaining = if bracket_end < remaining.len() {
                    &remaining[bracket_end + 1..] // skip ']'
                } else {
                    ""
                };
                remaining = remaining.trim_start();
                if let Some(class) = self.parse_raku_char_class(bracket_content, false) {
                    if adding {
                        positive_items.extend(class.items);
                    } else {
                        negative_items.extend(class.items);
                    }
                }
            } else {
                // Named class or Unicode property
                let class_end = Self::find_combined_class_part_end(remaining);
                let class_name = remaining[..class_end].trim();
                remaining = remaining[class_end..].trim_start();
                let computed = class_name
                    .strip_prefix(':')
                    .filter(|_| adding)
                    .and_then(|prop| self.property_expression_pattern(prop, false, mode));
                if let Some(pattern) = computed {
                    inline_branches.push(pattern);
                } else if let Some(prop) = class_name.strip_prefix(':') {
                    let item = ClassItem::UnicodePropItem {
                        name: prop.to_string(),
                        negated: false,
                    };
                    if adding {
                        positive_items.push(item);
                    } else {
                        negative_items.push(item);
                    }
                } else {
                    // Check if this is a known built-in character class name
                    // `<+ws>` calls the rule, which is no single character.
                    let is_whole_rule = matches!(class_name, "ws" | "ident" | "wb" | "ww");
                    let is_known_builtin =
                        is_whole_rule || Self::is_builtin_char_class_name(class_name);
                    // Check if the name resolves as a grammar token in the current package
                    let is_grammar_token =
                        !is_known_builtin && self.grammar_defines_token_or_proto(class_name);
                    // A grammar's own token of a built-in's name replaces the
                    // built-in, so a negation of it must resolve at match time.
                    let overrides_builtin =
                        is_known_builtin && self.grammar_overrides_builtin(class_name);
                    if !is_known_builtin && !is_grammar_token {
                        // "No such method" is a runtime resolution failure, not a
                        // parse-time syntax error: such patterns are meant to die
                        // at match time (`dies-ok`), not at compile time. In
                        // `Validate` mode treat the unknown name as opaque.
                        if mode == RegexParseMode::Match {
                            let msg = format!(
                                "No such method '{}' for invocant of type 'Match'",
                                class_name
                            );
                            PENDING_REGEX_ERROR.with(|e| {
                                *e.borrow_mut() = Some(RuntimeError::new(msg));
                            });
                            return None;
                        }
                    }
                    // A *positive* user-defined grammar token may match a
                    // MULTI-character sequence (e.g. `token name-sep { '::' }`),
                    // which a single-char char class cannot express. Try the
                    // parse-time static fold first (plain class items / inline
                    // branches — no per-char match-time resolution); when the
                    // token is not statically closed, fall back to the symbolic
                    // forms: positive tokens become subrule alternation branches,
                    // a negated token keeps the single-char CompositeClass
                    // negation (all the enumerated-class negative form supports).
                    if !adding && is_whole_rule && !overrides_builtin {
                        refused.push(class_name.to_string());
                        continue;
                    }
                    let fold = if is_grammar_token && mode == RegexParseMode::Match {
                        self.token_class_fold(class_name)
                    } else {
                        None
                    };
                    match fold {
                        Some(TokenClassFold::Chars(items)) => {
                            if adding {
                                positive_items.extend(items);
                            } else {
                                negative_items.extend(items);
                            }
                        }
                        Some(TokenClassFold::Inline(patterns)) if adding => {
                            inline_branches.extend(patterns);
                        }
                        _ => {
                            if adding && (is_grammar_token || is_whole_rule) {
                                subrule_branches.push(class_name.to_string());
                            } else {
                                let item = ClassItem::NamedBuiltin(class_name.to_string());
                                if adding {
                                    positive_items.push(item);
                                } else {
                                    if is_grammar_token || overrides_builtin {
                                        negative_has_grammar_token = true;
                                    }
                                    negative_items.push(item);
                                }
                            }
                        }
                    }
                }
            }
        }
        if lead_negative && positive_items.is_empty() && united.is_none() {
            lead_negative_items.append(&mut negative_items);
        }
        if let Some(prefix) = united {
            if subrule_branches.is_empty() && inline_branches.is_empty() {
                return Some(Self::union_alternation(
                    prefix,
                    positive_items,
                    negative_items,
                ));
            }
            // A grammar-token part after the fold: keep the folded prefix as
            // one more alternative of the subrule alternation below.
            inline_branches.push(RegexPattern::from_syntax(RegexPatternSyntax {
                tokens: vec![RegexToken {
                    atom: prefix,
                    quant: RegexQuant::One,
                    named_capture: None,
                    secondary_named_capture: None,
                    hash_capture: None,
                    force_list_capture: false,
                    ratchet: false,
                    frugal: false,
                    separator: None,
                    from_runtime_interpolation: false,
                    subrule_call_capture: false,
                    sym_literal_capture: false,
                    keeps_backtracking: false,
                }],
                anchor_start: false,
                anchor_end: false,
                ignore_case: false,
                ignore_mark: false,
                exact_mark: false,
            }));
        }
        if !lead_negative_items.is_empty()
            && !positive_items.is_empty()
            && subrule_branches.is_empty()
            && inline_branches.is_empty()
            && !negative_has_grammar_token
        {
            return Some(Self::union_with_negated_lead(
                lead_negative_items,
                positive_items,
                negative_items,
            ));
        }
        negative_items.splice(0..0, lead_negative_items);
        if positive_items.is_empty()
            && negative_items.is_empty()
            && subrule_branches.is_empty()
            && inline_branches.is_empty()
            && refused.is_empty()
        {
            return None;
        }
        if subrule_branches.is_empty() && inline_branches.is_empty() {
            // No user-subrule parts — the original char-class atoms.
            if positive_items.is_empty() {
                // A negated user grammar token (`<-restricted>`) must resolve at
                // match time, which the plain negated `CharClass` path cannot do —
                // route it through `CompositeClass` (empty positive = "any char").
                // With nothing taken away but whole rules it is "any char" too.
                if negative_has_grammar_token || negative_items.is_empty() {
                    return Some(RegexAtom::CompositeClass {
                        positive: positive_items,
                        negative: negative_items,
                    });
                }
                // Purely negated: <-alpha> means "any character NOT matching alpha"
                return Some(RegexAtom::CharClass(CharClass {
                    items: negative_items,
                    negated: true,
                }));
            }
            return Some(RegexAtom::CompositeClass {
                positive: positive_items,
                negative: negative_items,
            });
        }
        // The single-char portion of the enumerated class. Always a
        // `CompositeClass` (not a negated `CharClass`) so that negated
        // grammar-token items resolve at match time; the CompositeClass matcher
        // treats an empty `positive` as "any char" (see its `pos_match` fallback).
        //
        // With subrule/inline branches present, negative items that FOLLOW a
        // positive part are a SUBTRACTION from the built-up class (`<+pc -
        // [:]>` = pc's charset minus ':'), not a standalone "any char except
        // ..." branch — that reading would make the class match almost
        // anything. Emit them as a negative lookahead guarding every branch,
        // and only keep the class atom when positive single-char items carry
        // it. A class whose FIRST part is negative (`<-restricted +name-sep>`,
        // zef's REQUIRE name) starts from the full character set instead: its
        // negatives form the classic any-char-except branch, and the positive
        // subrules are plain unions with no guard.
        let first_part_negative = input.trim_start().starts_with('-');
        let neg_guard = if first_part_negative || negative_items.is_empty() {
            None
        } else {
            Some(RegexAtom::Lookaround {
                pattern: RegexPattern::from_syntax(RegexPatternSyntax {
                    tokens: vec![RegexToken {
                        atom: RegexAtom::CompositeClass {
                            positive: negative_items.clone(),
                            negative: vec![],
                        },
                        quant: RegexQuant::One,
                        named_capture: None,
                        secondary_named_capture: None,
                        hash_capture: None,
                        force_list_capture: false,
                        ratchet: false,
                        frugal: false,
                        separator: None,
                        from_runtime_interpolation: false,
                        subrule_call_capture: false,
                        sym_literal_capture: false,
                        keeps_backtracking: false,
                    }],
                    anchor_start: false,
                    anchor_end: false,
                    ignore_case: false,
                    ignore_mark: false,
                    exact_mark: false,
                }),
                negated: true,
                is_behind: false,
            })
        };
        let class_atom =
            if positive_items.is_empty() && (negative_items.is_empty() || !first_part_negative) {
                None
            } else {
                Some(RegexAtom::CompositeClass {
                    positive: positive_items,
                    negative: negative_items,
                })
            };
        // Desugar an enumerated class carrying positive user-subrules into an
        // LTM alternation: `<-restricted +name-sep>` -> `[ <name-sep> | <-restricted> ]`.
        // The subrule branches are non-capturing (char classes never capture).
        let make_pattern = |atom: RegexAtom| {
            RegexPattern::from_syntax(RegexPatternSyntax {
                tokens: vec![RegexToken {
                    atom,
                    quant: RegexQuant::One,
                    named_capture: None,
                    secondary_named_capture: None,
                    hash_capture: None,
                    force_list_capture: false,
                    ratchet: false,
                    frugal: false,
                    separator: None,
                    from_runtime_interpolation: false,
                    subrule_call_capture: false,
                    sym_literal_capture: false,
                    keeps_backtracking: false,
                }],
                anchor_start: false,
                anchor_end: false,
                ignore_case: false,
                ignore_mark: false,
                exact_mark: false,
            })
        };
        // Prepend the subtraction guard (if any) to a branch pattern.
        let guard_pattern = |mut p: RegexPattern| {
            if let Some(guard) = &neg_guard {
                p.tokens.insert(
                    0,
                    RegexToken {
                        atom: guard.clone(),
                        quant: RegexQuant::One,
                        named_capture: None,
                        secondary_named_capture: None,
                        hash_capture: None,
                        force_list_capture: false,
                        ratchet: false,
                        frugal: false,
                        separator: None,
                        from_runtime_interpolation: false,
                        subrule_call_capture: false,
                        sym_literal_capture: false,
                        keeps_backtracking: false,
                    },
                );
            }
            p
        };
        let mut branches: Vec<RegexPattern> = subrule_branches
            .into_iter()
            // Prefix with `.` so the subrule is matched *silently* (no named
            // capture) — a character class never captures.
            .map(|name| guard_pattern(make_pattern(RegexAtom::Named(format!(".{name}").into()))))
            .collect();
        // Statically-folded token bodies join the alternation directly (they
        // are closed patterns: no captures, no runtime resolution).
        branches.extend(inline_branches.into_iter().map(guard_pattern));
        if let Some(atom) = class_atom {
            branches.push(make_pattern(atom));
        }
        Some(RegexAtom::Alternation(branches))
    }

    /// Whether a bracket-class string (`[a..z] +digit`) is followed by a
    /// `+`/`-` named-class combination after its closing `]`. Used to route
    /// `<[...] +name>` enumerated classes to `parse_combined_class`.
    /// Whether every part of a composed class (`[a] - [b] + [c]`) is a
    /// bracketed set, which is all [`Self::parse_bracket_char_class`] reads.
    /// A named or property part (`+[\N] -name -[\h]`) needs
    /// [`Self::parse_combined_class`] although the expression ends in `]`
    /// (#20628).
    // Cost: O(n), n = bytes of `s`.
    pub fn bracket_class_parts_all_bracketed(s: &str) -> bool {
        let mut remaining = s.trim();
        let mut first = true;
        while !remaining.is_empty() {
            if let Some(rest) = remaining
                .strip_prefix('+')
                .or_else(|| remaining.strip_prefix('-'))
            {
                remaining = Self::skip_charclass_whitespace_and_comments(rest);
            } else if !first {
                return false;
            }
            first = false;
            let Some(after_open) = remaining.strip_prefix('[') else {
                return false;
            };
            let bracket_end = Self::find_bracket_end(after_open);
            if bracket_end >= after_open.len() {
                return true;
            }
            remaining =
                Self::skip_charclass_whitespace_and_comments(&after_open[bracket_end + 1..]);
        }
        true
    }

    pub fn bracket_class_has_combination_tail(s: &str) -> bool {
        let Some(after_open) = s.strip_prefix('[') else {
            return false;
        };
        let bracket_end = Self::find_bracket_end(after_open);
        if bracket_end >= after_open.len() {
            return false; // unterminated bracket
        }
        let tail = after_open[bracket_end + 1..].trim_start();
        tail.starts_with('+') || tail.starts_with('-')
    }

    /// Find the end of a named class part in a combined class expression.
    /// Stops at `+`, `-`, or end of string, but handles kebab-case names.
    fn find_combined_class_part_end(s: &str) -> usize {
        // Look for + or - that isn't part of a kebab-case name
        // A kebab-case name uses - between word characters
        let bytes = s.as_bytes();
        for i in 0..bytes.len() {
            if bytes[i] == b'+' {
                return i;
            }
            if bytes[i] == b'-' {
                // Check if this is a kebab separator (between word chars)
                let prev_is_word =
                    i > 0 && (bytes[i - 1].is_ascii_alphanumeric() || bytes[i - 1] == b'_');
                let next_is_word = i + 1 < bytes.len()
                    && (bytes[i + 1].is_ascii_alphanumeric() || bytes[i + 1] == b'_');
                if prev_is_word && next_is_word {
                    // It's a kebab separator, continue
                    continue;
                }
                return i;
            }
        }
        s.len()
    }
}

/// Whether the range just read has surrogate code points at both ends (so it
/// is empty); clears the flags either way.
// Cost: O(1).
fn take_empty_surrogate_range() -> bool {
    let start = RANGE_START_SURROGATE.with(|f| f.replace(false));
    let end = RANGE_END_SURROGATE.with(|f| f.replace(false));
    start && end
}

/// The character a `\x` escape names as the *end* of a class range
/// (`<[\xA0..\xD8FF]>`). A surrogate is no character (no string holds one), so
/// a range ending in one ends at the last scalar value below the surrogates,
/// as rakudo matches it.
// Cost: O(k), k = number of digits.
fn range_end_codepoint(hex: &str) -> Option<char> {
    let value = u32::from_str_radix(hex, 16).ok()?;
    if (0xD800..=0xDFFF).contains(&value) {
        RANGE_END_SURROGATE.with(|f| f.set(true));
        return Some('\u{D7FF}');
    }
    char::from_u32(value)
}

/// The start of a class range written as a surrogate (`<[\xD800..\xE000]>`)
/// begins at the first scalar value above the surrogates.
// Cost: O(k), k = number of digits.
fn range_start_surrogate(hex: &str) -> Option<char> {
    let value = u32::from_str_radix(hex, 16).ok()?;
    let surrogate = (0xD800..=0xDFFF).contains(&value);
    if surrogate {
        RANGE_START_SURROGATE.with(|f| f.set(true));
    }
    surrogate.then_some('\u{E000}')
}
