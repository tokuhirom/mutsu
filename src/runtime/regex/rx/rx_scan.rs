//! The unanchored scan loop inside the compiled engine (#10315): one entry for
//! all the candidate start positions of a scan, instead of one engine entry
//! (guards, program lookup, scratch state) per position.

use super::rx_entry::{Goal, SCRATCH, program_or_raise};
use super::rx_levels::Levels;
use super::super::regex_prefilter_scan::ScanPositions;
use super::{RxOp, RxProgram};
use crate::runtime::Interpreter;
use crate::runtime::regex_types::{RegexCaptures, RegexPattern};
use crate::symbol::Symbol;

/// The leading atom of a program shaped `X{min,} tail` with `min >= 1`, no
/// upper bound, and a `tail` that only tests one-grapheme atoms (possibly
/// repeated) and the subject's end, then matches. The run may sit inside a
/// capture group or an alias (`(\w+) '=' (\d+)`, `$<k>=[\w+] '='`): the ops
/// that record a capture's span (`Mark`, `PosBase` before the run and
/// anywhere in `tail`, `CloseCapture` of a group that holds no capture of its
/// own, `Named`) never fail and decide nothing about whether the match
/// succeeds, only what a successful one captures.
///
/// For such a program a start `p` that fails makes every start `q` that is
/// the cursor after some iteration of `p`'s `X` run fail too: from `q` the
/// run reaches the same end, so it offers `tail` a subset of the positions
/// `p` offered (it has at least one iteration fewer, and `min >= 1` means the
/// positions `p` offered include every one `q` could), and `tail` holds
/// nothing that reads the start, a capture or the code's result to decide
/// anything, so it answers the same at the same position.
// Cost: O(t), t = the ops, bounded by `LEAD_RUN_MAX_OPS`.
fn leading_run(program: &RxProgram) -> Option<u32> {
    /// A longer program is not worth the analysis for a prune that only helps
    /// short scans' constant factor; it also bounds the analysis itself.
    const LEAD_RUN_MAX_OPS: usize = 16;
    if program.ops.len() > LEAD_RUN_MAX_OPS || program.has_call || program.has_code {
        return None;
    }
    let lead = program.lead_pc as usize;
    let RxOp::AtomRun {
        atom,
        min,
        max: u32::MAX,
        ..
    } = program.ops[lead]
    else {
        return None;
    };
    if min == 0 {
        return None;
    }
    program.ops[lead + 1..]
        .iter()
        .all(|op| {
            matches!(
                op,
                RxOp::Atom(_)
                    | RxOp::AtomRun { .. }
                    | RxOp::AssertEnd
                    | RxOp::Match
                    | RxOp::Mark(_)
                    | RxOp::PosBase(_)
                    | RxOp::CloseCapture { nested: false, .. }
                    | RxOp::Named { .. }
            )
        })
        .then_some(atom)
}

/// The atom and minimum of a program that is one greedy run with no upper
/// bound and nothing after it (`AtomRun`, then `Match`): its first match at
/// a start is the run's full length when that is at least the minimum, and
/// no match there otherwise.
// Cost: O(1).
fn lone_run(program: &RxProgram) -> Option<(u32, u32)> {
    match program.ops.as_slice() {
        [
            RxOp::AtomRun {
                atom,
                min,
                max: u32::MAX,
                ..
            },
            RxOp::Match,
        ] if !program.has_call && !program.has_code => Some((*atom, *min)),
        _ => None,
    }
}

impl Interpreter {
    /// The first start in `starts` (an unanchored scan's candidate positions,
    /// in order) at which `pattern` matches, with the match's end and
    /// captures: [`Interpreter::rx_match_first`] at each start, but the
    /// pattern's guards, program and scratch state are looked up once for the
    /// scan rather than once per position, and (see [`leading_run`]) the
    /// starts inside a failed start's leading run are not tried.
    // Cost: O(1) per start that fails at once, plus the matches attempted.
    pub(in crate::runtime::regex) fn rx_scan_first(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        starts: ScanPositions<'_>,
        pkg: Symbol,
    ) -> Option<(usize, usize, RegexCaptures)> {
        if super::super::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get)
            || pattern.ignore_mark
        {
            for start in starts {
                if let Some((end, caps)) = self.rx_match_first(pattern, chars, start, pkg) {
                    return Some((start, end, caps));
                }
            }
            return None;
        }
        let program = program_or_raise(pattern)?;
        let mut found = None;
        self.rx_scan_loop(&program, chars, starts, pkg, false, |start, end, levels| {
            found = Some((start, end, levels.take_top()));
            None
        });
        found
    }

    /// Every leftmost, non-overlapping match of `pattern` among `starts`, as
    /// `(start, end)` char spans, at most `limit` of them: `.comb(rx)` and the
    /// other walks that want only the spans. See [`Self::rx_scan_spans_with`];
    /// code blocks are inert, as in `rx_match_first_no_code`.
    // Cost: O(n) positions scanned plus the engine's work at each admitted
    // start; O(1) per match beyond that, n = chars of the subject.
    pub(in crate::runtime::regex) fn rx_scan_all_spans(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        starts: ScanPositions<'_>,
        pkg: Symbol,
        limit: usize,
    ) -> Option<Vec<(usize, usize)>> {
        let mut spans = Vec::new();
        if limit == 0 {
            if super::super::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get)
                || pattern.ignore_mark
            {
                return None;
            }
            program_or_raise(pattern)?;
            return Some(spans);
        }
        self.rx_scan_spans_with(pattern, chars, starts, pkg, false, |start, end| {
            spans.push((start, end));
            spans.len() < limit
        })?;
        Some(spans)
    }

    /// Every leftmost, non-overlapping match of `pattern` among `starts`, as
    /// `(start, end)` char spans handed to `on_span` in order, until it
    /// answers `false`. One engine entry for the whole walk (the scratch
    /// state, guards and program are taken once, the scan's candidate
    /// iterator is advanced past each match rather than rebuilt), and no
    /// match snapshots its captures. The walk resumes after each match, one
    /// char further after an empty one.
    ///
    /// Without `full_match` the pattern's code blocks do not run, as in
    /// `rx_match_first_no_code`, and a span is the cursor's start and end.
    /// With it, the caller needs the spans a full match would report, so a
    /// pattern a span walk would answer differently is declined: one holding
    /// a code block (a full match runs it) or setting a `<(` / `)>` capture
    /// marker at its own level (a full match narrows its span to them).
    /// `None` (before any span is reported) when the pattern needs the
    /// per-start entry instead: LTM measurement, `:ignoremark`, a pattern
    /// declined as above, or a construct the engine does not compile.
    // Cost: O(n) positions scanned plus the engine's work at each admitted
    // start; O(1) per match beyond that, n = chars of the subject.
    pub(in crate::runtime::regex) fn rx_scan_spans_with(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        starts: ScanPositions<'_>,
        pkg: Symbol,
        full_match: bool,
        mut on_span: impl FnMut(usize, usize) -> bool,
    ) -> Option<()> {
        if super::super::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get)
            || pattern.ignore_mark
        {
            return None;
        }
        let program = program_or_raise(pattern)?;
        if full_match
            && (program.has_code || super::rx_capture_ops::pattern_sets_capture_marker(pattern))
        {
            return None;
        }
        let saved = program
            .has_code
            .then(|| super::super::regex_helpers::CODE_ATOMS_INERT.with(|f| f.replace(true)));
        self.rx_scan_loop(&program, chars, starts, pkg, true, |start, end, _| {
            on_span(start, end).then_some(if end > start { end } else { start + 1 })
        });
        if let Some(saved) = saved {
            super::super::regex_helpers::CODE_ATOMS_INERT.with(|f| f.set(saved));
        }
        Some(())
    }

    /// The scan loop both entries share: try each start of `starts` (pruning
    /// the futile ones a failed start's leading run proves, see
    /// [`leading_run`]) and hand every match to `on_match`, which answers the
    /// position the scan resumes from, or `None` to stop. The match's captures
    /// wait in the levels the callback is handed, for it to move out
    /// (`Levels::take_top`) if it wants them; with `ends_only` the run files
    /// no grammar instance on them either.
    // Cost: as `rx_scan_first`, per match handed out.
    fn rx_scan_loop(
        &mut self,
        program: &RxProgram,
        chars: &[char],
        mut starts: ScanPositions<'_>,
        pkg: Symbol,
        ends_only: bool,
        mut on_match: impl FnMut(usize, usize, &mut Levels) -> Option<usize>,
    ) {
        let lead = leading_run(program);
        // A scan of a program that is one greedy run and nothing else
        // (`\d+`, `<[a..z]>+`, `\s+`) answers each start with the run
        // itself: the greedy run's full length is the first end the engine
        // would reach, and nothing after it can fail. Such a program has no
        // capture op and no call, so a full match's captures are the empty
        // pattern level the engine would have reset at that start.
        let lone = lone_run(program);
        let _region = crate::profile::enter(crate::profile::Region::Regex);
        let mut scratch = SCRATCH.with(|s| s.borrow_mut().pop()).unwrap_or_default();
        // Where the cursor stood after each iteration of the last failed
        // start's leading run (ascending), and how far the starts have got.
        let mut skip: Vec<usize> = Vec::new();
        let mut skip_at = 0usize;
        while let Some(start) = starts.next() {
            if lead.is_some() {
                while skip.get(skip_at).is_some_and(|&q| q < start) {
                    skip_at += 1;
                }
                if skip.get(skip_at) == Some(&start) {
                    continue;
                }
            }
            crate::vm::vm_stats_regex_vm::record_regex_vm_run();
            let goal = if ends_only { Goal::FirstEnd } else { Goal::First };
            let result = if let Some((atom, min)) = lone {
                if !ends_only {
                    scratch.levels.reset(start);
                }
                let ends = &mut scratch.ends;
                ends.clear();
                let n = self.rx_atom_run(program, atom as usize, chars, start, u32::MAX, pkg, ends);
                let end = ends.last().copied().unwrap_or(start);
                // As the engine's own run of a leading atom leaves it.
                scratch.first_run = (end, n);
                (n >= min).then_some(end)
            } else if program.has_call {
                self.rx_run_in::<true>(program, chars, start, pkg, goal, None, &mut scratch)
            } else {
                self.rx_run_in::<false>(program, chars, start, pkg, goal, None, &mut scratch)
            };
            if let Some(end) = result {
                match on_match(start, end, &mut scratch.levels) {
                    Some(resume) => {
                        starts.advance_to(resume);
                        skip.clear();
                        skip_at = 0;
                        continue;
                    }
                    None => break,
                }
            }
            if let Some(atom) = lead {
                // The engine's own run of the leading atom left its end and
                // length behind: iterations of one character each leave every
                // start up to the end futile, so the iterator skips them
                // rather than yielding each one only to discard it.
                let (end, n) = scratch.first_run;
                if end == start + n as usize {
                    starts.advance_to(end + 1);
                    continue;
                }
                skip.clear();
                skip_at = 0;
                self.rx_atom_run(program, atom as usize, chars, start, u32::MAX, pkg, &mut skip);
            }
        }
        SCRATCH.with(|s| s.borrow_mut().push(scratch));
    }
}
