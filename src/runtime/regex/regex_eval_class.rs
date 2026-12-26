use super::super::*;
use super::regex_helpers::{CaseFoldIter, map_pos, matches_named_builtin, strip_marks_pattern};
use super::regex_prefilter::regex_scan_positions;
use crate::builtins::cclass;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;
use crate::ucd::gc::{GeneralCategory, general_category};

impl Interpreter {
    pub(super) fn regex_match_class_ignorecase(
        &mut self,
        class: &CharClass,
        c: char,
        ignore_case: bool,
    ) -> bool {
        class_matches_ignorecase(class, c, ignore_case)
    }
}

/// Whether `c` is in `class`, with `:i` applied when `ignore_case`.
///
/// A free function, not an `Interpreter` method, because the whole
/// class evaluator is pure — and the ADR-0099 Stage 1 scan prefilter
/// (`regex_prefilter_analysis.rs`) needs to evaluate a class over the ASCII
/// range at *analysis* time, where there is no `&mut Interpreter` to hand and
/// where a second, independently-written membership table would be exactly the
/// silent-drift hazard the ADR's constraint 1 warns about. Deriving the
/// prefilter's first-set through the engine's own predicate makes the two
/// unable to disagree.
pub(super) fn class_matches_ignorecase(class: &CharClass, c: char, ignore_case: bool) -> bool {
    if !ignore_case {
        return class_matches(class, c);
    }
    // `:i` folds a literal character or an explicit range, but not membership
    // of a named built-in class or a Unicode property: `<upper>` still means
    // "an uppercase character" under `:i`, not "any case variant of one" —
    // rakudo's `:i` governs literal comparison, not class membership (#8498).
    // Handled per item (rather than folding the whole class at once, as
    // before) so a class mixing a literal with a named builtin still folds
    // the literal half.
    let matched = class.items.iter().any(|item| match item {
        ClassItem::NamedBuiltin(name) => matches_named_builtin(name, c),
        ClassItem::UnicodePropItem { name, negated } => {
            let m = check_unicode_property(name, c);
            if *negated { !m } else { m }
        }
        // Rakudo puts a letter into the class with its other case, and tests a
        // range with the subject's: `ſ` is in `<[A..Z]>`, but not in `<[S]>`.
        // A case of several letters (`ß` is `SS`) is no member.
        ClassItem::Char(entry) => {
            if entry.is_ascii() {
                entry.eq_ignore_ascii_case(&c)
            } else {
                *entry == c
                    || entry.to_lowercase().eq([c])
                    || entry.to_uppercase().eq([c])
                    // `ǅ` is a third case of `ǆ`.
                    || (general_category(c) == GeneralCategory::Lt
                        && entry.to_lowercase().eq(c.to_lowercase()))
            }
        }
        _ => {
            let single_item_class = CharClass {
                items: vec![item.clone()],
                negated: false,
            };
            CaseFoldIter::new(c).any(|variant| class_matches(&single_item_class, variant))
        }
    });
    if class.negated { !matched } else { matched }
}

/// Match the logical newline class against the CRLF grapheme. Explicit
/// `\n` uses [`ClassItem::Newline`]; raw characters and ranges still name
/// individual codepoints and cannot match inside the pair.
// Cost: O(k), k = class items; the temporary filtered class is O(k) space.
pub(super) fn class_matches_crlf(class: &CharClass, ignore_case: bool) -> bool {
    if class
        .items
        .iter()
        .any(|item| matches!(item, ClassItem::IgnoreMarkDerived))
    {
        // `:ignoremark` matches classes against the grapheme's base codepoint
        // (CR for CRLF), while `\n` remains a logical newline class.
        return class_matches_ignorecase(class, '\r', ignore_case);
    }
    let logical_items = class
        .items
        .iter()
        .filter(|item| {
            !matches!(
                item,
                ClassItem::Char(_) | ClassItem::Range(..) | ClassItem::Grapheme(_)
            )
        })
        .cloned()
        .collect();
    class_matches_ignorecase(
        &CharClass {
            negated: class.negated,
            items: logical_items,
        },
        '\n',
        ignore_case,
    )
}

/// Whether a grapheme of several codepoints whose base is `c` is in `class`
/// (no `Grapheme` entry matched it). An enumerated character or range names
/// one codepoint, which such a cluster never equals, so only the class's
/// other items (`\w`, `\s`, `<:L>`, ...) are asked, of the base. Hence
/// `"x\x[301]"` is in `<-[a..z]>` and `<[\w]>` but not in `<[a..z\s]>`.
// Cost: O(k), k = items in the class.
pub(super) fn class_matches_cluster_base(class: &CharClass, c: char, ignore_case: bool) -> bool {
    let rest = CharClass {
        negated: class.negated,
        items: class
            .items
            .iter()
            .filter(|item| {
                !matches!(
                    item,
                    ClassItem::Char(_) | ClassItem::Range(..) | ClassItem::Grapheme(_)
                )
            })
            .cloned()
            .collect(),
    };
    class_matches_ignorecase(&rest, c, ignore_case)
}

/// Whether `c` is in `class` (case-sensitively). See
/// [`class_matches_ignorecase`] for why this is a free function.
pub(super) fn class_matches(class: &CharClass, c: char) -> bool {
    {
        let mut matched = false;
        for item in &class.items {
            match item {
                ClassItem::Range(a, b) => {
                    if *a <= c && c <= *b {
                        matched = true;
                        break;
                    }
                }
                // A multi-codepoint grapheme can never equal one `char`. The
                // whole-grapheme comparison happens at the atom, which is the
                // only place that has the subject text to compare against; see
                // the `CharClass` arm in `regex_match_atom_simple`.
                ClassItem::Grapheme(_) => {}
                ClassItem::Char(ch) => {
                    if *ch == c {
                        matched = true;
                        break;
                    }
                }
                ClassItem::Newline => {
                    if cclass::is_newline(c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::IgnoreMarkDerived => {}
                ClassItem::Digit => {
                    if cclass::is_digit(c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::NegDigit => {
                    if !cclass::is_digit(c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::Word => {
                    if cclass::is_word(c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::NegWord => {
                    if !cclass::is_word(c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::Space => {
                    if cclass::is_space(c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::NegSpace => {
                    if !cclass::is_space(c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::HorizSpace => {
                    if cclass::is_horiz_space(c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::NegHorizSpace => {
                    if !cclass::is_horiz_space(c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::VertSpace => {
                    if matches!(
                        c,
                        '\n' | '\r'
                            | '\u{000B}'
                            | '\u{000C}'
                            | '\u{0085}'
                            | '\u{2028}'
                            | '\u{2029}'
                    ) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::NegVertSpace => {
                    if !matches!(
                        c,
                        '\n' | '\r'
                            | '\u{000B}'
                            | '\u{000C}'
                            | '\u{0085}'
                            | '\u{2028}'
                            | '\u{2029}'
                    ) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::NotNewline => {
                    if !cclass::is_newline(c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::Any => {
                    matched = true;
                    break;
                }
                ClassItem::NamedBuiltin(name) => {
                    if matches_named_builtin(name, c) {
                        matched = true;
                        break;
                    }
                }
                ClassItem::UnicodePropItem { name, negated } => {
                    let prop_match = check_unicode_property(name, c);
                    if if *negated { !prop_match } else { prop_match } {
                        matched = true;
                        break;
                    }
                }
            }
        }
        if class.negated { !matched } else { matched }
    }
}

impl Interpreter {
    /// Find all non-overlapping regex matches using the capturing path,
    /// returning (start, end) pairs and captures (including code blocks).
    /// The search (and any code block's side effects) stops after `limit`
    /// matches.
    pub(crate) fn regex_find_all_with_caps_limited(
        &mut self,
        pattern: &str,
        text: &str,
        limit: usize,
    ) -> Vec<(usize, usize, RegexCaptures)> {
        let parsed = match self.parse_regex_for_match(pattern) {
            Some(p) => p,
            None => return Vec::new(),
        };
        let pkg = self.current_package_sym();
        let target = MatchTarget::new(text);
        let _target_scope = super::regex_helpers::MatchTargetScope::enter(target.clone());
        let chars = target.chars();
        let mut results = Vec::new();
        let mut pos = 0;
        while pos <= chars.len() && results.len() < limit {
            let mut found = None;
            if parsed.anchor_start {
                if pos == 0
                    && let Some((end, mut caps)) =
                        self.regex_match_end_from_caps_in_pkg(&parsed, chars, 0, pkg)
                {
                    caps.finish_span(0, end);
                    caps.set_target(Some(target.clone()));
                    found = Some((0, end, caps));
                }
            } else {
                for start in regex_scan_positions(self, &parsed, chars, pos, pkg) {
                    if let Some((end, mut caps)) =
                        self.regex_match_end_from_caps_in_pkg(&parsed, chars, start, pkg)
                    {
                        caps.finish_span(start, end);
                        caps.set_target(Some(target.clone()));
                        found = Some((start, end, caps));
                        break;
                    }
                }
            }
            match found {
                Some((start, end, caps)) => {
                    results.push((start, end, caps));
                    pos = if end > start { end } else { start + 1 };
                }
                None => break,
            }
            if parsed.anchor_start {
                break;
            }
        }
        if let Some((_, _, last)) = results.last() {
            self.persist_embedded_my_decls(last, &HashSet::new());
        }
        results
    }

    /// Find all non-overlapping regex matches, returning (start, end) char-index pairs.
    pub(crate) fn regex_find_all(&mut self, pattern: &str, text: &str) -> Vec<(usize, usize)> {
        self.regex_find_all_limited(pattern, text, usize::MAX)
    }

    /// [`Interpreter::regex_find_all`] stopping after `limit` matches.
    pub(crate) fn regex_find_all_limited(
        &mut self,
        pattern: &str,
        text: &str,
        limit: usize,
    ) -> Vec<(usize, usize)> {
        self.regex_find_all_from(pattern, text, 0, limit)
    }

    /// [`Interpreter::regex_find_all_limited`] searching from char index
    /// `from` on: the same spans an unlimited search from 0 reports that
    /// start at or after `from`, when `from` is where the previous call left
    /// off (the end of its last match, or one past an empty one). A lazy
    /// `comb(Regex)` resumes with it (#9929).
    // Cost: O(n) to build the subject's chars (n = chars of `text`), plus the
    // engine's scan from `from` up to the `limit`-th match.
    pub(crate) fn regex_find_all_from(
        &mut self,
        pattern: &str,
        text: &str,
        from: usize,
        limit: usize,
    ) -> Vec<(usize, usize)> {
        let parsed = match self.parse_regex_for_match(pattern) {
            Some(p) => p,
            None => return Vec::new(),
        };
        let pkg = self.current_package_sym();
        // `:m` matches on the mark-stripped subject (and pattern literals);
        // the scan walks stripped space and every span is mapped back.
        let target = MatchTarget::new(text);
        let _target_scope = super::regex_helpers::MatchTargetScope::enter(target.clone());
        let orig_len = target.chars().len();
        let strips = super::rx::ignoremark_strips_subject(&parsed);
        let stripped = strips.then(|| target.stripped());
        if strips && from > 0 {
            // A position in the subject is not one in its mark-stripped form:
            // search from the start and keep the spans past `from` (rare:
            // `:ignoremark` on a long subject pulled a prefix at a time).
            return self
                .regex_find_all_from(pattern, text, 0, usize::MAX)
                .into_iter()
                .filter(|&(start, _)| start >= from)
                .take(limit)
                .collect();
        }
        let parsed = if strips {
            strip_marks_pattern(&parsed)
        } else {
            parsed
        };
        // The target already holds the subject as chars; borrow them rather
        // than decoding the text a second time.
        let chars: &[char] = match &stripped {
            Some(s) => s.chars(),
            None => target.chars(),
        };
        // The common shape (unanchored, unstripped) walks the whole subject in
        // one engine entry.
        if from > chars.len() {
            return Vec::new();
        }
        // One with code may declare variables, which only the captures carry.
        let has_code = super::rx::pattern_contains_code(&parsed);
        let mut last_caps = None;
        if !parsed.anchor_start && stripped.is_none() && !has_code {
            let starts = regex_scan_positions(self, &parsed, chars, from, pkg);
            if let Some(spans) = self.rx_scan_all_spans(&parsed, chars, starts, pkg, limit) {
                return spans;
            }
        }
        let mut results = Vec::new();
        let mut pos = from;
        while pos <= chars.len() && results.len() < limit {
            let search_start = if parsed.anchor_start { 0 } else { pos };
            let mut found = None;
            if parsed.anchor_start {
                if pos == 0
                    && let Some(end) = self.regex_match_end_keeping(
                        &parsed,
                        chars,
                        0,
                        pkg,
                        has_code.then_some(&mut last_caps),
                    )
                {
                    found = Some((0, end));
                }
            } else {
                for start in regex_scan_positions(self, &parsed, chars, search_start, pkg) {
                    if let Some(end) = self.regex_match_end_keeping(
                        &parsed,
                        chars,
                        start,
                        pkg,
                        has_code.then_some(&mut last_caps),
                    ) {
                        found = Some((start, end));
                        break;
                    }
                }
            }
            match found {
                Some((start, end)) => {
                    match &stripped {
                        Some(s) => results.push((
                            map_pos(start, s.stripped_map(), orig_len),
                            map_pos(end, s.stripped_map(), orig_len),
                        )),
                        None => results.push((start, end)),
                    }
                    // Advance past the match (at least 1 to avoid infinite loop)
                    pos = if end > start { end } else { start + 1 };
                }
                None => break,
            }
            if parsed.anchor_start {
                break;
            }
        }
        if let Some(last) = &last_caps {
            self.persist_embedded_my_decls(last, &HashSet::new());
        }
        results
    }

    /// Where `pattern` ends when it matches at `start`. `kept` takes the
    /// captures of the match when the caller wants them.
    // Cost: one attempt at `start`.
    fn regex_match_end_keeping(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        start: usize,
        pkg: Symbol,
        kept: Option<&mut Option<RegexCaptures>>,
    ) -> Option<usize> {
        let Some(kept) = kept else {
            return self.regex_match_end_from_in_pkg(pattern, chars, start, pkg);
        };
        let (end, caps) = self.regex_match_end_from_caps_in_pkg(pattern, chars, start, pkg)?;
        *kept = Some(caps);
        Some(end)
    }
}

/// The characters the `<+a -b>` composite-class arm tests one class item
/// against, at a subject character it has already resolved to `effective_c`
/// (`\r` of a `\r\n` cluster arrives here as `\n`).
///
/// A free function for the same reason [`class_matches_ignorecase`] is one:
/// the ADR-0099 Stage 1 scan prefilter has to ask the same question at
/// *analysis* time, over the ASCII range, and a second reading of what `:i`
/// expands a character to would be exactly the silent-drift hazard the ADR's
/// constraint 1 warns about.
pub(super) fn composite_probe_chars(effective_c: char, ignore_case: bool) -> Vec<char> {
    if ignore_case {
        CaseFoldIter::new(effective_c).collect()
    } else {
        vec![effective_c]
    }
}

/// Whether a composite-class item matches on **character evidence alone** —
/// the built-in predicate, the Unicode property, or the plain class item.
///
/// This is the whole of the arm's test except for one thing: a
/// [`ClassItem::NamedBuiltin`] the built-in predicate rejects falls back, in
/// the engine, to resolving a *grammar token* of that name and matching it
/// against the remaining input. That half needs the subject and the invocant
/// package, so it stays at the call site (`regex_match_atom_simple.rs`) and
/// the prefilter handles it by declining (`regex_prefilter_composite.rs`).
///
/// Answering `true` here therefore means the engine's arm answers `true` too,
/// in either direction: the character half runs first and short-circuits. That
/// is what lets the prefilter both *admit* a character on this evidence and
/// *reject* one a negative item matches on it.
pub(super) fn composite_item_matches(item: &ClassItem, chars_to_check: &[char]) -> bool {
    // `chars_to_check[0]` is always the subject's own (unfolded) character:
    // `composite_probe_chars` -- via `CaseFoldIter::new` -- pushes it first
    // before any case-fold variant, and returns a single-element slice
    // holding just it when `:i` is off.
    let Some(&orig_c) = chars_to_check.first() else {
        return false;
    };
    match item {
        // `:i` folds a literal character/range comparison, but not membership
        // of a named built-in class or a Unicode property: `<+upper>` still
        // means "an uppercase character" under `:i`, not "any case variant of
        // one" -- test the subject's own character only (#8498).
        ClassItem::NamedBuiltin(n) => matches_named_builtin(n, orig_c),
        ClassItem::UnicodePropItem { name, negated } => {
            let m = check_unicode_property(name, orig_c);
            if *negated { !m } else { m }
        }
        _ => {
            let class = CharClass {
                items: vec![item.clone()],
                negated: false,
            };
            chars_to_check.iter().any(|ch| class_matches(&class, *ch))
        }
    }
}
