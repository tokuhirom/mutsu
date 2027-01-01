use super::super::*;
use super::regex_helpers::{map_pos, strip_marks_pattern};
use super::regex_prefilter::regex_scan_positions;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

/// One match's span, capture texts for replacements, and span-bearing capture
/// slots for the Match object left in `$/`.
pub(crate) type MatchWithAllCaptures = (
    usize,
    usize,
    Vec<String>,
    HashMap<String, Vec<String>>,
    RegexCaptures,
);

/// Which matches a walk over a text collects.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(in crate::runtime) enum MatchWalk {
    /// `:g`: each match from where the one before it ended.
    Global,
    /// `.match(…, :ov)`: each match from one past where the search that found
    /// the one before it started.
    OverlapStart,
    /// `m:ov//`: from one past the `.from` of the one before it, which a `<(`
    /// moves: `"abc" ~~ m:ov/. <( ./` finds `b` alone.
    OverlapFrom,
    /// `:ex`: every end at every start.
    Exhaustive,
}

impl Interpreter {

    /// Match `pattern` anchored at the start of `text` and require it to cover the
    /// whole text (what `Grammar.parse` needs). When it only matches a PREFIX —
    /// so the parse fails — the best-ranked partial match is written to `partial`.
    /// `Grammar.parse(:actions(...))` needs that: Rakudo dispatches the start
    /// rule's action whenever the start rule matched, even though the parse as a
    /// whole then fails on the leftover text.
    pub(in crate::runtime) fn regex_match_with_captures_full_from_start_tracking_partial(
        &mut self,
        pattern: &str,
        text: &str,
        partial: &mut Option<RegexCaptures>,
    ) -> Option<RegexCaptures> {
        let parsed = self.parse_regex_for_match(pattern)?;
        let commits = crate::runtime::regex_parser::RegexParser::is_ratcheted(pattern);
        let pkg = self.current_package_sym();
        let target = MatchTarget::new(text);
        let _target_scope = super::regex_helpers::MatchTargetScope::enter(target.clone());
        let orig_chars = target.chars();

        if super::rx::ignoremark_strips_subject(&parsed) {
            let stripped = target.stripped();
            let stripped_chars = stripped.chars();
            let stripped_parsed = strip_marks_pattern(&parsed);
            let orig_len = orig_chars.len();
            let mut matches =
                self.regex_match_ends_stop_at_full(&stripped_parsed, stripped_chars, 0, pkg, commits);
            if matches.is_empty() {
                return None;
            }
            // Sort DESCENDING by (end, captures…) with a STABLE sort so that
            // equal-key matches keep their incoming priority order (the DFS
            // returns highest-priority first). Then take the FIRST full match.
            // Using ascending `sort_by_key` + `.rev().find(...)` was wrong: `.rev()`
            // inverts the priority order of equal-key matches, so the LOWEST-priority
            // alternative of a `||`/`|` tie won (`^ [ <a> || <b> ] $` picked `<b>`).
            matches.sort_by_key(|x| std::cmp::Reverse(full_match_rank(x)));
            let (end, mut caps) = matches
                .into_iter()
                .find(|(end, _)| *end == stripped_chars.len())?;
            caps.finish_span(0, end);
            super::regex_helpers::remap_caps_spans(&mut caps, stripped.stripped_map(), orig_len);
            caps.set_target(Some(target));
            return Some(caps);
        }

        let mut matches = self.regex_match_ends_stop_at_full(&parsed, orig_chars, 0, pkg, commits);
        if matches.is_empty() {
            return None;
        }
        // See the comment in the ignore_mark branch above: DESCENDING stable sort
        // then take the first full match, so equal-key `||`/`|` ties keep the
        // highest-priority alternative instead of inverting it via `.rev()`.
        matches.sort_by_key(|x| std::cmp::Reverse(full_match_rank(x)));
        let Some(full_idx) = matches.iter().position(|(end, _)| *end == orig_chars.len()) else {
            // No full match, so `.parse` fails — but hand the longest partial
            // match back so an action-driven parse can still dispatch what the
            // start rule DID match, the way Rakudo's reduce-time dispatch does.
            if !matches.is_empty() {
                let (end, mut caps) = matches.swap_remove(0);
                caps.finish_span(0, end);
                caps.set_target(Some(target));
                *partial = Some(caps);
            }
            return None;
        };
        let (end, mut caps) = matches.swap_remove(full_idx);
        caps.finish_span(0, end);
        caps.set_target(Some(target));
        Some(caps)
    }

    /// Match regex searching from a specific character position (non-anchored).
    /// Unlike `regex_match_with_captures_at` which only matches starting exactly
    /// at `pos`, this tries each position from `from_pos` onwards until a match
    /// is found (like `:c(N)` / `:continue(N)` in Raku).
    // Cost: O(1) setup when `text` is a `Str` payload primed by the entry point
    // (`MatchTarget::primed_subject`), else O(n), n = chars of `text`, to build
    // the MatchTarget; plus the search from `from_pos`.
    pub(crate) fn regex_match_with_captures_from(
        &mut self,
        pattern: &str,
        text: &str,
        from_pos: usize,
    ) -> Option<RegexCaptures> {
        let target = MatchTarget::new(text);
        self.regex_match_with_captures_from_target(pattern, &target, from_pos)
    }

    /// Every match of `pattern` in `text` that starts at or after the char
    /// position `from` -- every end at every start, in the order of
    /// backtracking, as `:exhaustive` needs (`.match(…, :c(from), :ex)`).
    // Cost: as `regex_match_captures_impl`.
    pub(in crate::runtime) fn regex_match_all_with_captures_from(
        &mut self,
        pattern: &str,
        text: &str,
        from: usize,
    ) -> Vec<RegexCaptures> {
        self.regex_match_captures_kept(pattern, text, MatchWalk::Exhaustive, from)
    }

    /// The first way `pattern` matches at each position of `text` from the
    /// char position `from` on: `m:ov//` ([`MatchWalk::OverlapFrom`]) and
    /// `.match(…, :ov)` ([`MatchWalk::OverlapStart`]).
    // Cost: as `regex_match_captures_impl`.
    pub(in crate::runtime) fn regex_match_overlapping_from(
        &mut self,
        pattern: &str,
        text: &str,
        from: usize,
        walk: MatchWalk,
    ) -> Vec<RegexCaptures> {
        self.regex_match_captures_kept(pattern, text, walk, from)
    }

    /// The non-overlapping matches of `pattern` in `text`, scanning from the
    /// char position `from` (`m:g//`, `.match(…, :c(from), :g)`). At each start
    /// it keeps ONLY the highest-DFS-priority (canonical greedy/frugal) match
    /// end -- the one the single-match engine would pick -- instead of every
    /// possible end, and skips a start a previously accepted match (or the
    /// offset `from`) already covers.
    ///
    /// Both halves matter for the plain `:g` path. Collecting every end and then
    /// keeping the longest per start (as `select_non_overlapping_matches` does)
    /// forces a top-level frugal quantifier (`.*?`) to its greedy length, so
    /// `"aXbXcX" ~~ m:g/.*?X/` answered one match ("aXbXcX") instead of three.
    /// And running the pattern at a position that is discarded afterwards still
    /// runs a `{ ... }` block inside it, so
    /// `"aa bb" ~~ m:g/( \w* { $c++ } )/` left `$c` at 12 where raku leaves it
    /// at 4 -- raku finds one match, commits to it and resumes the scan after it.
    ///
    /// A zero-width match does not advance the barrier, so a `\w*` matching
    /// empty right after a previous match is still reported -- exactly the
    /// `from >= last_end` test the post-filter applied.
    // Cost: as `regex_match_captures_impl`.
    pub(in crate::runtime) fn regex_match_non_overlapping_from(
        &mut self,
        pattern: &str,
        text: &str,
        from: usize,
    ) -> Vec<RegexCaptures> {
        self.regex_match_captures_kept(pattern, text, MatchWalk::Global, from)
    }

    /// [`Self::regex_match_captures_impl`], after which the variables the
    /// pattern declares hold what the last match gave them.
    // Cost: as `regex_match_captures_impl`.
    fn regex_match_captures_kept(
        &mut self,
        pattern: &str,
        text: &str,
        walk: MatchWalk,
        min_start: usize,
    ) -> Vec<RegexCaptures> {
        let found =
            self.regex_match_captures_impl(pattern, text, walk, min_start);
        if let Some(last) = found.last() {
            self.persist_embedded_my_decls(last, &HashSet::new());
        }
        found
    }

    /// Whether `:ratchet` is in force where `pattern` ends, as `:!r` and `:r`
    /// written in it leave it. A last atom that matches nothing carries it.
    // Cost: O(n), n = the length of the pattern (one parse).
    fn regex_ends_ratcheted(&mut self, pattern: &str) -> bool {
        let Some(probe) = self.parse_regex_for_match(&format!("{pattern}\n<?>")) else {
            return false;
        };
        let mut level: &RegexPattern = &probe;
        while let Some(last) = level.tokens.last() {
            match &last.atom {
                RegexAtom::Alternation(branches)
                | RegexAtom::SequentialAlternation(branches)
                | RegexAtom::Conjunction(branches)
                    if !branches.is_empty() =>
                {
                    level = &branches[branches.len() - 1];
                }
                _ => return last.ratchet,
            }
        }
        false
    }

    // Cost: O(n + r log r) plus engine work, n = chars of `text`, r = matches
    // kept; one MatchTarget shared by every match.
    fn regex_match_captures_impl(
        &mut self,
        pattern: &str,
        text: &str,
        walk: MatchWalk,
        min_start: usize,
    ) -> Vec<RegexCaptures> {
        let Some(parsed) = self.parse_regex_for_match(pattern) else {
            return Vec::new();
        };
        let canonical_only = walk != MatchWalk::Exhaustive;
        let skip_covered = walk == MatchWalk::Global;
        let after_overlap = |start: usize, from: usize| match walk {
            MatchWalk::OverlapStart => start + 1,
            MatchWalk::OverlapFrom => from + 1,
            MatchWalk::Global | MatchWalk::Exhaustive => 0,
        };
        // `:ex` backtracks into the regex for the next match, the scan for a
        // start included, and one that ends under `:ratchet` has thrown its
        // backtrack points away: it has only the first match.
        let first_only = !canonical_only && self.regex_ends_ratcheted(pattern);
        let pkg = self.current_package_sym();
        let target = MatchTarget::new(text);
        let _target_scope = super::regex_helpers::MatchTargetScope::enter(target.clone());
        let orig_chars = target.chars();

        if super::rx::ignoremark_strips_subject(&parsed) {
            let stripped = target.stripped();
            let stripped_chars = stripped.chars();
            let stripped_parsed = strip_marks_pattern(&parsed);
            let orig_len = orig_chars.len();
            let mut out = Vec::new();
            let mut starts = Vec::new();
            if stripped_parsed.anchor_start {
                starts.push(0usize);
            } else {
                starts.extend(regex_scan_positions(
                    self,
                    &stripped_parsed,
                    stripped_chars,
                    0,
                    pkg,
                ));
            }
            let mut last_end = 0usize;
            // `starts` are positions of the stripped text, `last_end` one of
            // the original: the scan resumes where the last match ended in the
            // text it runs over.
            let mut last_stripped_end = 0usize;
            let mut next_overlap = 0usize;
            for start in starts {
                if (skip_covered && start < last_stripped_end) || start < next_overlap {
                    continue;
                }
                // `canonical_only` keeps only the first end anyway, and the
                // DFS walk finds it first -- so ask for one and let the walk
                // stop, instead of exploring the whole backtracking tree and
                // running a `{ ... }` block in the pattern once per discarded
                // end.
                let ends = if canonical_only {
                    self.regex_match_end_from_caps_in_pkg(
                        &stripped_parsed,
                        stripped_chars,
                        start,
                        pkg,
                    )
                    .into_iter()
                    .collect()
                } else {
                    self.regex_match_ends_from_caps_in_pkg(
                        &stripped_parsed,
                        stripped_chars,
                        start,
                        pkg,
                    )
                };
                for (end, mut caps) in ends {
                    caps.finish_span(start, end);
                    next_overlap = after_overlap(start, caps.from);
                    super::regex_helpers::remap_caps_spans(
                        &mut caps,
                        stripped.stripped_map(),
                        orig_len,
                    );
                    caps.set_target(Some(target.clone()));
                    // The offset is in the original subject's chars.
                    if caps.from < min_start {
                        break;
                    }
                    if skip_covered {
                        if caps.from < last_end {
                            break;
                        }
                        last_end = caps.cursor_pos();
                        last_stripped_end = end;
                    }
                    out.push(caps);
                    if first_only {
                        return out;
                    }
                    if canonical_only {
                        break;
                    }
                }
            }
            return out;
        }

        let mut out = Vec::new();
        let mut starts = Vec::new();
        if parsed.anchor_start {
            starts.push(0usize);
        } else {
            starts.extend(regex_scan_positions(self, &parsed, orig_chars, min_start, pkg));
        }
        let mut last_end = min_start;
        let mut next_overlap = 0usize;
        for start in starts {
            if start < min_start || (skip_covered && start < last_end) || start < next_overlap {
                continue;
            }
            // See the `ignore_mark` twin above: one end is all `canonical_only`
            // keeps, and the walk finds it first.
            let ends: Vec<_> = if canonical_only {
                self.regex_match_end_from_caps_in_pkg(&parsed, orig_chars, start, pkg)
                    .into_iter()
                    .collect()
            } else {
                self.regex_match_ends_from_caps_in_pkg(&parsed, orig_chars, start, pkg)
            };
            for (end, mut caps) in ends {
                caps.finish_span(start, end);
                next_overlap = after_overlap(start, caps.from);
                caps.set_target(Some(target.clone()));
                // A capture group can report a span starting BEFORE this start
                // position (`caps.capture_start`), so the barrier is re-tested
                // against the reported span, not against `start`.
                if skip_covered {
                    if caps.from < last_end {
                        break;
                    }
                    last_end = caps.cursor_pos();
                }
                out.push(caps);
                if first_only {
                    return out;
                }
                if canonical_only {
                    break;
                }
            }
        }
        out
    }

    /// Find the first match from `min_pos` against a subject already
    /// materialized as a [`MatchTarget`], returning its span plus every capture
    /// text: the positional list and the per-name lists (a substitution needs
    /// the named ones to bind `$<name>` in its replacement and in the `$/` it
    /// leaves behind). Unlike `regex_find_first`, this preserves full-text
    /// context for zero-width assertions.
    ///
    /// Taking a target rather than a `&str` is the point: this is the scan step
    /// of every global substitution (`.subst(:g)`, `s:g///`), called once per
    /// match over one unchanging subject. Deriving the subject's char vector
    /// per call made those O(matches x subject) -- 23.2 s to substitute in a
    /// 640 KB string where rakudo takes 0.79 s, with 66% of the instructions of
    /// an ordinary 32 KB substitution inside that one `collect` (#8247). Build
    /// the target once, outside the loop.
    ///
    /// `memo` carries the pattern's parse from one find of the loop to the
    /// next ([`super::regex_scan_parse_memo::ScanParseMemo`]).
    pub(crate) fn regex_find_first_from_with_all_captures_in(
        &mut self,
        pattern: &str,
        memo: &mut super::regex_scan_parse_memo::ScanParseMemo,
        target: &MatchTarget,
        min_pos: usize,
    ) -> Option<MatchWithAllCaptures> {
        let parsed = self.parse_regex_for_scan(pattern, memo)?;
        self.regex_find_first_from_with_all_captures_in_parsed(&parsed, target, min_pos)
    }

    /// Value-aware counterpart to [`Self::regex_find_first_from_with_all_captures_in`].
    /// A parser-created regex can carry a source tree whose structure is more
    /// precise than its compatibility spelling, notably for a leading anchor
    /// separated from the first atom by sigspace whitespace. Preserve that
    /// provenance for callers such as native `.subst` that receive the regex
    /// value itself.
    pub(crate) fn regex_find_first_from_with_all_captures_in_value(
        &mut self,
        regex: &Value,
        target: &MatchTarget,
        min_pos: usize,
    ) -> Option<MatchWithAllCaptures> {
        let parsed = self.parse_regex_value(regex)?;
        self.regex_find_first_from_with_all_captures_in_parsed(&parsed, target, min_pos)
    }

    fn regex_find_first_from_with_all_captures_in_parsed(
        &mut self,
        parsed: &RegexPattern,
        target: &MatchTarget,
        min_pos: usize,
    ) -> Option<MatchWithAllCaptures> {
        let pkg = self.current_package_sym();
        let _target_scope = super::regex_helpers::MatchTargetScope::enter(target.clone());
        let orig_chars = target.chars();
        // Past the end there is nothing to match; `:m` would clamp the position
        // to the end of the stripped text and find `/$/` there again.
        if min_pos > orig_chars.len() || (parsed.anchor_start && min_pos > 0) {
            return None;
        }
        if super::rx::ignoremark_strips_subject(parsed) {
            let stripped = target.stripped();
            let stripped_chars = stripped.chars();
            let stripped_parsed = strip_marks_pattern(parsed);
            let orig_len = orig_chars.len();
            let stripped_min = stripped.original_to_stripped(min_pos);
            let search_start = if stripped_parsed.anchor_start {
                0
            } else {
                stripped_min
            };
            for start in
                regex_scan_positions(self, &stripped_parsed, stripped_chars, search_start, pkg)
            {
                if let Some((end, mut caps)) = self.regex_match_end_from_caps_in_pkg(
                    &stripped_parsed,
                    stripped_chars,
                    start,
                    pkg,
                ) {
                    // Remap the capture spans back to original-subject space so
                    // the derived texts keep their combining marks (pre-P4 the
                    // stored text axis returned mark-stripped text here).
                    caps.finish_span(start, end);
                    super::regex_helpers::remap_caps_spans(
                        &mut caps,
                        stripped.stripped_map(),
                        orig_len,
                    );
                    return Some((
                        caps.from,
                        caps.to,
                        super::regex_helpers::pos_slot_texts(&caps.positional, orig_chars),
                        super::regex_helpers::named_slot_texts(&caps.named, orig_chars),
                        caps,
                    ));
                }
            }
            return None;
        }
        let search_start = if parsed.anchor_start { 0 } else { min_pos };
        let starts = regex_scan_positions(self, parsed, orig_chars, search_start, pkg);
        let (start, end, mut caps) = self.rx_scan_first(parsed, orig_chars, starts, pkg)?;
        self.persist_embedded_my_decls(&caps, &HashSet::new());
        // `<( … )>` narrows the reported match to the marked region even
        // though the pattern consumed more, exactly as the other match
        // entry points do. `.subst`'s native fast path spans a
        // replacement with what this returns, so ignoring the markers
        // would overwrite the context the pattern only looked at
        // (`'xaby'.subst(/a <( b )>/, 'Z')` is `xaZy`, not `xZy`).
        caps.finish_span(start, end);
        Some((
            caps.from,
            caps.to,
            super::regex_helpers::pos_slot_texts(&caps.positional, orig_chars),
            super::regex_helpers::named_slot_texts(&caps.named, orig_chars),
            caps,
        ))
    }

    pub(crate) fn regex_find_first(&mut self, pattern: &str, text: &str) -> Option<(usize, usize)> {
        let parsed = self.parse_regex_for_match(pattern)?;
        let target = MatchTarget::new(text);
        // A pattern with code may declare variables, which only the captures
        // carry.
        if super::rx::pattern_contains_code(&parsed) {
            return self
                .regex_match_parsed_from_target(&parsed, &target, 0)
                .map(|caps| (caps.from, caps.to));
        }
        let pkg = self.current_package_sym();
        let _target_scope = super::regex_helpers::MatchTargetScope::enter(target.clone());

        // When :m (ignoremark) is set, strip combining marks from both text and
        // pattern literals, match on stripped forms, then map positions back.
        if super::rx::ignoremark_strips_subject(&parsed) {
            let orig_chars = target.chars();
            let stripped = target.stripped();
            let stripped_chars = stripped.chars();
            let stripped_parsed = strip_marks_pattern(&parsed);
            let orig_len = orig_chars.len();

            if stripped_parsed.anchor_start {
                return self
                    .regex_match_end_from_in_pkg(&stripped_parsed, stripped_chars, 0, pkg)
                    .map(|end| {
                        (
                            map_pos(0, stripped.stripped_map(), orig_len),
                            map_pos(end, stripped.stripped_map(), orig_len),
                        )
                    });
            }
            for start in regex_scan_positions(self, &stripped_parsed, stripped_chars, 0, pkg) {
                if let Some(end) =
                    self.regex_match_end_from_in_pkg(&stripped_parsed, stripped_chars, start, pkg)
                {
                    return Some((
                        map_pos(start, stripped.stripped_map(), orig_len),
                        map_pos(end, stripped.stripped_map(), orig_len),
                    ));
                }
            }
            return None;
        }

        let chars: Vec<char> = text.chars().collect();
        if parsed.anchor_start {
            return self
                .regex_match_end_from_in_pkg(&parsed, &chars, 0, pkg)
                .map(|end| (0, end));
        }
        for start in regex_scan_positions(self, &parsed, &chars, 0, pkg) {
            if let Some(end) = self.regex_match_end_from_in_pkg(&parsed, &chars, start, pkg) {
                return Some((start, end));
            }
        }
        None
    }

    pub(in crate::runtime) fn regex_match_len_at_start(
        &mut self,
        pattern: &str,
        text: &str,
    ) -> Option<usize> {
        let captures = self.regex_match_with_captures(pattern, text)?;
        if captures.from == 0 {
            Some(captures.to)
        } else {
            None
        }
    }

    pub(super) fn regex_match_len_at_start_in_pkg(
        &mut self,
        pattern: &str,
        text: &str,
        pkg: Symbol,
        owner_pkg: Symbol,
    ) -> Option<usize> {
        // Match in the dispatch package, compile embedded code in the rule's
        // declaration package, and isolate writes from the no-capture matcher.
        self.with_regex_rule_package_context(Some(owner_pkg), |interp| {
            interp.run_regex_sub_eval_here(None, |interp| {
                let _dispatch_guard = interp.enter_package_guarded_sym(pkg);
                interp.regex_match_len_at_start(pattern, text)
            })
        })
    }
}

/// Ranking key for selecting the best full (anchored) match: prefer the
/// longest end, then more captures. Equal keys are left to the caller's
/// STABLE sort, which preserves DFS priority order (highest priority first).
fn full_match_rank(m: &(usize, RegexCaptures)) -> (usize, usize, usize) {
    let (end, caps) = m;
    let total_named: usize = caps.named.values().map(|v| v.nodes.len()).sum();
    (*end, caps.positional.len(), total_named)
}
