use super::super::*;

/// Unicode case-fold a single character. Returns the folded chars.
/// Uses the "uppercase then lowercase" approximation of full Unicode case folding.
/// Examples: 'ß' -> ['s','s'], 'ﬁ' -> ['f','i'], 'A' -> ['a']
// Cost: O(1); an ASCII character allocates one `Vec` and nothing else.
pub(super) fn casefold_char(c: char) -> Vec<char> {
    casefold_iter(c).collect()
}

/// [`casefold_char`] as an iterator, which allocates nothing for an ASCII
/// character: its fold is its ASCII lowercase (upper- then lower-casing an
/// ASCII character never leaves ASCII or changes length). Every other
/// character takes the general upper-then-lower conversion.
// Cost: O(1).
pub(super) fn casefold_iter(c: char) -> CaseFolded {
    if c.is_ascii() {
        CaseFolded::Ascii(Some(c.to_ascii_lowercase()))
    } else {
        CaseFolded::Other(
            c.to_uppercase()
                .collect::<String>()
                .to_lowercase()
                .chars()
                .collect::<Vec<char>>()
                .into_iter(),
        )
    }
}

/// The characters one character case-folds to; see [`casefold_iter`].
pub(super) enum CaseFolded {
    Ascii(Option<char>),
    Other(std::vec::IntoIter<char>),
}

impl Iterator for CaseFolded {
    type Item = char;

    fn next(&mut self) -> Option<char> {
        match self {
            CaseFolded::Ascii(c) => c.take(),
            CaseFolded::Other(chars) => chars.next(),
        }
    }
}

/// Whether two character sequences have the same case-folded spelling.
///
/// Keep the comparison alongside [`casefold_char`]: regex atoms, graphemes,
/// and named literal fallbacks must not each grow their own notion of `:i`.
/// It runs once per `:i` literal attempt, so it folds through
/// [`casefold_iter`]: an ASCII comparison allocates nothing.
// Cost: O(n), n = the longer sequence's length.
pub(super) fn casefold_eq(
    left: impl IntoIterator<Item = char>,
    right: impl IntoIterator<Item = char>,
) -> bool {
    left.into_iter()
        .flat_map(casefold_iter)
        .eq(right.into_iter().flat_map(casefold_iter))
}

/// Returns true if a character case-folds to more than one character.
fn has_multichar_fold(c: char) -> bool {
    // No ASCII character has a multi-character fold, and answering that with a
    // range check instead of two case conversions and a `Vec` matters: the
    // whole-subject scan in [`needs_casefold_expansion`] runs this once per
    // character on every `:i` match, which made a failing `:i` scan over a
    // 640 KB ASCII subject spend most of its time deciding that no expansion
    // was needed (ADR-0099 Stage 1, #8272).
    if c.is_ascii() {
        return false;
    }
    casefold_char(c).len() > 1
}

/// Case-fold text characters, expanding multi-char folds (e.g., 'ﬁ' -> 'f','i').
/// Returns folded chars and a position map from folded index to original char index.
/// The sentinel for one-past-end is also appended to the position map.
pub(super) fn casefold_text(orig_chars: &[char]) -> (Vec<char>, Vec<usize>) {
    let mut folded_chars: Vec<char> = Vec::new();
    let mut pos_map: Vec<usize> = Vec::new();

    for (idx, &c) in orig_chars.iter().enumerate() {
        for fc in casefold_iter(c) {
            folded_chars.push(fc);
            pos_map.push(idx);
        }
    }
    // sentinel for one-past-end
    pos_map.push(orig_chars.len());
    (folded_chars, pos_map)
}

/// Check whether text or pattern contains any characters with multi-char case folds.
pub(super) fn needs_casefold_expansion(
    chars: &[char],
    pattern: &RegexPattern,
    var_may_fold: &dyn Fn(&str) -> bool,
) -> bool {
    // Check text
    for &c in chars {
        if has_multichar_fold(c) {
            return true;
        }
    }
    // Check pattern literals
    pattern_has_multichar_fold(pattern, var_may_fold)
}

fn pattern_has_multichar_fold(
    pattern: &RegexPattern,
    var_may_fold: &dyn Fn(&str) -> bool,
) -> bool {
    for token in &pattern.tokens {
        if atom_has_multichar_fold(&token.atom, var_may_fold) {
            return true;
        }
    }
    false
}

fn atom_has_multichar_fold(atom: &RegexAtom, var_may_fold: &dyn Fn(&str) -> bool) -> bool {
    match atom {
        RegexAtom::Literal(ch) => has_multichar_fold(*ch),
        // The value is read at match time and may hold a ligature, unless it
        // is a Regex object: that keeps its own adverbs and never folds.
        RegexAtom::VarInterp(name) | RegexAtom::VarInterpMarkless(name) => var_may_fold(name),
        RegexAtom::CharClass(class) => {
            !class.negated
                && class
                    .items
                    .iter()
                    .any(|item| matches!(item, ClassItem::Char(ch) if has_multichar_fold(*ch)))
        }
        RegexAtom::Group(p) | RegexAtom::CaptureGroup(p) => pattern_has_multichar_fold(p, var_may_fold),
        RegexAtom::Alternation(alts)
        | RegexAtom::SequentialAlternation(alts)
        | RegexAtom::Conjunction(alts) => alts.iter().any(|p| pattern_has_multichar_fold(p, var_may_fold)),
        RegexAtom::GoalMatch { goal, inner, .. } => {
            pattern_has_multichar_fold(goal, var_may_fold)
                || pattern_has_multichar_fold(inner, var_may_fold)
        }
        RegexAtom::Lookaround { pattern, .. } => pattern_has_multichar_fold(pattern, var_may_fold),
        _ => false,
    }
}

/// Case-fold all literal atoms in a RegexPattern (recursively).
/// Multi-char folds (e.g., 'ß' -> 'ss') are expanded into Group patterns
/// containing multiple Literal tokens.
/// [`casefold_pattern`], memoized on the pattern.
pub(super) fn casefold_pattern_cached(pattern: &RegexPattern) -> Arc<RegexPattern> {
    Arc::clone(
        pattern
            .derived
            .folded
            .get_or_init(|| Arc::new(casefold_pattern(pattern))),
    )
}

pub(super) fn casefold_pattern(pattern: &RegexPattern) -> RegexPattern {
    RegexPattern::from_syntax(RegexPatternSyntax {
        tokens: pattern.tokens.iter().flat_map(casefold_token).collect(),
        anchor_start: pattern.anchor_start,
        anchor_end: pattern.anchor_end,
        ignore_case: pattern.ignore_case,
        ignore_mark: pattern.ignore_mark,
        exact_mark: false,
    })
}

/// Case-fold the sub-pattern of a `%` / `%%` quantifier separator, if present.
fn casefold_separator(sep: &Option<Box<RegexSeparatorSpec>>) -> Option<Box<RegexSeparatorSpec>> {
    sep.as_ref().map(|s| {
        Box::new(RegexSeparatorSpec {
            pattern: casefold_pattern(&s.pattern),
            allow_trailing: s.allow_trailing,
        })
    })
}

fn casefold_token(token: &RegexToken) -> Vec<RegexToken> {
    let folded_atom = casefold_atom(&token.atom);
    match folded_atom {
        CasefoldedAtom::Single(atom) => vec![RegexToken {
            atom,
            quant: token.quant.clone(),
            named_capture: token.named_capture.clone(),
            secondary_named_capture: token.secondary_named_capture.clone(),
            hash_capture: token.hash_capture.clone(),
            force_list_capture: token.force_list_capture,
            ratchet: token.ratchet,
            frugal: token.frugal,
            separator: casefold_separator(&token.separator),
            from_runtime_interpolation: false,
            subrule_call_capture: token.subrule_call_capture,
            sym_literal_capture: token.sym_literal_capture,
            keeps_backtracking: false,
        }],
        CasefoldedAtom::Multiple(chars) => {
            // A literal that expanded to multiple chars (e.g., 'ß' -> 's','s').
            // Wrap them in a Group so they're matched as a sequence.
            let inner_tokens: Vec<RegexToken> = chars
                .into_iter()
                .map(|c| RegexToken {
                    atom: RegexAtom::Literal(c),
                    quant: RegexQuant::One,
                    named_capture: None,
                    secondary_named_capture: None,
                    hash_capture: None,
                    force_list_capture: false,
                    ratchet: token.ratchet,
                    frugal: false,
                    separator: None,
                    from_runtime_interpolation: false,
                    subrule_call_capture: false,
                    sym_literal_capture: false,
                    keeps_backtracking: false,
                })
                .collect();
            let group = RegexPattern::from_syntax(RegexPatternSyntax {
                tokens: inner_tokens,
                anchor_start: false,
                anchor_end: false,
                ignore_case: false,
                ignore_mark: false,
                exact_mark: false,
            });
            vec![RegexToken {
                atom: RegexAtom::Group(group),
                quant: token.quant.clone(),
                named_capture: token.named_capture.clone(),
                secondary_named_capture: token.secondary_named_capture.clone(),
                hash_capture: token.hash_capture.clone(),
                force_list_capture: token.force_list_capture,
                ratchet: token.ratchet,
                frugal: token.frugal,
                separator: casefold_separator(&token.separator),
                from_runtime_interpolation: false,
                subrule_call_capture: token.subrule_call_capture,
                sym_literal_capture: token.sym_literal_capture,
                keeps_backtracking: false,
            }]
        }
    }
}

enum CasefoldedAtom {
    Single(RegexAtom),
    Multiple(Vec<char>),
}

fn casefold_atom(atom: &RegexAtom) -> CasefoldedAtom {
    match atom {
        RegexAtom::Literal(ch) => {
            let folded = casefold_char(*ch);
            if folded.len() == 1 {
                CasefoldedAtom::Single(RegexAtom::Literal(folded[0]))
            } else {
                CasefoldedAtom::Multiple(folded)
            }
        }
        RegexAtom::Named(name) => {
            // Case-fold the literal name text
            let folded: String = name.chars().flat_map(casefold_char).collect();
            CasefoldedAtom::Single(RegexAtom::Named(folded.into()))
        }
        RegexAtom::Group(p) => CasefoldedAtom::Single(RegexAtom::Group(casefold_pattern(p))),
        RegexAtom::CaptureGroup(p) => {
            CasefoldedAtom::Single(RegexAtom::CaptureGroup(casefold_pattern(p)))
        }
        RegexAtom::Alternation(alts) => CasefoldedAtom::Single(RegexAtom::Alternation(
            alts.iter().map(casefold_pattern).collect(),
        )),
        RegexAtom::SequentialAlternation(alts) => CasefoldedAtom::Single(
            RegexAtom::SequentialAlternation(alts.iter().map(casefold_pattern).collect()),
        ),
        RegexAtom::Conjunction(branches) => CasefoldedAtom::Single(RegexAtom::Conjunction(
            branches.iter().map(casefold_pattern).collect(),
        )),
        RegexAtom::GoalMatch {
            goal,
            inner,
            goal_text,
        } => CasefoldedAtom::Single(RegexAtom::GoalMatch {
            goal: casefold_pattern(goal),
            inner: casefold_pattern(inner),
            goal_text: goal_text.clone(),
        }),
        RegexAtom::Lookaround {
            pattern,
            negated,
            is_behind,
        } => CasefoldedAtom::Single(RegexAtom::Lookaround {
            pattern: casefold_pattern(pattern),
            negated: *negated,
            is_behind: *is_behind,
        }),
        RegexAtom::CharClass(class) if !class.negated => {
            CasefoldedAtom::Single(casefold_char_class(class))
        }
        other => CasefoldedAtom::Single(other.clone()),
    }
}

/// Turn a positive character class into folded alternatives when one of its
/// entries expands to multiple codepoints. A character class normally consumes
/// one character, but an entry such as `ß` has the folded spelling `ss`; in
/// folded match space that entry must therefore be represented by a sequence,
/// not by a single `CharClass` edge. Keeping the ordinary entries in one class
/// preserves the class's set semantics while the expanded entries become
/// non-capturing literal branches.
fn casefold_char_class(class: &CharClass) -> RegexAtom {
    let mut single_items = Vec::new();
    let mut expanded = Vec::new();

    for item in &class.items {
        match item {
            ClassItem::Char(ch) => {
                let folded = casefold_char(*ch);
                if folded.len() == 1 {
                    single_items.push(ClassItem::Char(folded[0]));
                } else {
                    expanded.push(folded);
                }
            }
            ClassItem::Range(start, end) => {
                let folded_start = casefold_char(*start);
                let folded_end = casefold_char(*end);
                if folded_start.len() == 1 && folded_end.len() == 1 {
                    single_items.push(ClassItem::Range(folded_start[0], folded_end[0]));
                } else {
                    // A range whose endpoint has a multi-character fold has
                    // no useful one-edge representation in folded space. Keep
                    // the original range; this fallback does not affect the
                    // expanded-entry path.
                    single_items.push(item.clone());
                }
            }
            other => single_items.push(other.clone()),
        }
    }

    let mut branches = Vec::new();
    if !single_items.is_empty() {
        branches.push(one_atom_pattern(
            RegexAtom::CharClass(CharClass {
                negated: false,
                items: single_items,
            }),
            false,
        ));
    }
    branches.extend(expanded.into_iter().map(|chars| {
        RegexPattern::from_syntax(RegexPatternSyntax {
            tokens: chars
                .into_iter()
                .map(|ch| RegexToken {
                    atom: RegexAtom::Literal(ch),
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
                })
                .collect(),
            anchor_start: false,
            anchor_end: false,
            ignore_case: false,
            ignore_mark: false,
            exact_mark: false,
        })
    }));
    match branches.len() {
        0 => RegexAtom::CharClass(CharClass {
            negated: false,
            items: Vec::new(),
        }),
        1 => {
            let branch = branches.pop().unwrap();
            if branch.tokens.len() == 1 {
                branch.syntax.tokens.into_iter().next().unwrap().atom
            } else {
                RegexAtom::Group(branch)
            }
        }
        _ => RegexAtom::Alternation(branches),
    }
}

pub(super) fn one_atom_pattern(atom: RegexAtom, ignore_case: bool) -> RegexPattern {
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
        ignore_case,
        ignore_mark: false,
        exact_mark: false,
    })
}

#[cfg(test)]
#[path = "regex_casefold_tests.rs"]
mod tests;
