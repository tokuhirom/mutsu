//! The regex engine's entry points (ADR-0135), the per-pattern program memo,
//! and the pool of VM scratch state a run borrows.

use std::sync::Arc;

use super::rx_frame::{Choice, FMark, Frame};
use super::rx_levels::Levels;
use super::{RxProgram, rx_compile};
use crate::runtime::Interpreter;
use crate::runtime::regex_types::{RegexCaptures, RegexPattern};
use crate::symbol::Symbol;
use crate::core_ext::RegexPatternRegexEngineCachesExt;

/// What a run is looking for at the pattern's own `Match`.
pub(super) enum Goal<'a> {
    /// The first match in priority order.
    First,
    /// [`Goal::First`]'s end alone: the match's captures are not snapshotted
    /// (the run answers empty ones), for a caller that wants only the span.
    FirstEnd,
    /// The first match that ends exactly at this position, as the walk's
    /// `regex_match_branch_ending_at` picks one from the full end list.
    End(usize),
    /// Every match in priority order: all of them, or (`wanted`, for
    /// `Grammar.parse`) up to and including the first that covers the whole
    /// subject.
    Ends {
        out: &'a mut Vec<(usize, RegexCaptures)>,
        wanted: EndsWanted,
    },
}

/// Which ends of a pattern a run collects.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(in crate::runtime::regex) enum EndsWanted {
    All,
    /// Up to and including the first that covers the whole subject.
    UpToFull,
    /// The first alone: the pattern commits to it.
    First,
}

impl EndsWanted {
    /// Whether the end `pos` of a subject of `len` chars is the last wanted.
    // Cost: O(1).
    pub(super) fn ends_at(self, pos: usize, len: usize) -> bool {
        match self {
            EndsWanted::All => false,
            EndsWanted::UpToFull => pos == len,
            EndsWanted::First => true,
        }
    }
}

/// The VM's growable state, reused across engine entries instead of being
/// reallocated per start position. Taken out of the thread-local pool for
/// one run and put back after.
#[derive(Default)]
pub(super) struct Scratch {
    /// The register arena: one window per active frame (`rx_frame`).
    pub(super) regs: Vec<usize>,
    /// Register writes to undo on backtrack: (index into `regs`, old value).
    pub(super) reg_trail: Vec<(usize, usize)>,
    pub(super) stack: Vec<Choice>,
    /// The frame state of the choice points pushed inside a callee (`FMark`).
    pub(super) fmarks: Vec<FMark>,
    /// The frame arena: every call frame that may still run or be resumed in.
    pub(super) frames: Vec<Frame>,
    /// A proto call's ranking, before it is known to need a choice point.
    pub(super) proto_rank: Vec<usize>,
    pub(super) ends: Vec<usize>,
    pub(super) levels: Levels,
    pub(super) ltm_order: Vec<(usize, (usize, usize))>,
    /// The LTM rankings this run measured (`regex_ltm_run_memo`).
    pub(super) ltm_memo: crate::runtime::regex::regex_ltm_run_memo::LtmRunMemo,
    /// Where the program's first op, when it is an `AtomRun`, left the cursor
    /// at the last run, and its iteration count (`rx_scan` reads it to skip the
    /// starts a failed leading run makes futile without running it again).
    pub(super) first_run: (usize, u32),
}

thread_local! {
    // Boxed, so taking one out for a run moves a pointer rather than the
    // whole struct: a run happens once per unanchored start position. A pool,
    // because a run can nest (a lookaround's pattern runs inside the run that
    // tests it), and each level keeps its own warm scratch. The boxes are
    // the point: popping one out moves a pointer, not the struct.
    #[allow(clippy::vec_box)]
    pub(super) static SCRATCH: std::cell::RefCell<Vec<Box<Scratch>>> = const { std::cell::RefCell::new(Vec::new()) };
}

/// The pattern's compiled program, compiled at most once per pattern.
// Cost: O(1) after the first call per pattern; O(t) on it, t = tokens.
/// [`program_for`] for a mark-stripped whole-`:m` rule body run as a frame
/// over a subject that has marks ([`RxProgram::markless`]).
// Cost: O(1) once compiled; the first call compiles, O(t), t = tokens.
pub(super) fn markless_program_for(pattern: &RegexPattern) -> Option<&Arc<RxProgram>> {
    pattern
        .engine()
        .rx_markless_program
        .get_or_init(|| rx_compile::compile_markless(pattern).ok().map(Arc::new))
        .as_ref()
}

/// The markless program a whole-`:m` `pattern` with a mark-exact level runs
/// as over the subject itself (#18847): the stripped subject the other `:m`
/// patterns run over no longer holds the marks such a level compares. `None`
/// for a pattern that is not `:m`, has no such level, or whose levels the
/// markless compile does not cover; that pattern keeps the stripped run.
// Cost: O(1) once compiled; the first call strips and compiles, O(t).
pub(in crate::runtime::regex) fn exact_markless_program(
    pattern: &RegexPattern,
) -> Option<&Arc<RxProgram>> {
    if !pattern.ignore_mark {
        return None;
    }
    let stripped = super::super::regex_helpers::strip_marks_pattern_keep_exact(pattern)?;
    markless_program_for(stripped)
}

/// Whether a match of `pattern` runs over the mark-stripped subject, the
/// way a whole-`:m` pattern does unless [`exact_markless_program`] runs it
/// over the subject itself. The entry points that strip the subject before
/// they scan it ask this.
// Cost: as `exact_markless_program`.
pub(in crate::runtime::regex) fn ignoremark_strips_subject(pattern: &RegexPattern) -> bool {
    pattern.ignore_mark && exact_markless_program(pattern).is_none()
}

pub(super) fn program_for(pattern: &RegexPattern) -> Option<&Arc<RxProgram>> {
    pattern
        .engine()
        .rx_program
        .get_or_init(|| {
            let compiled = rx_compile::compile(pattern);
            crate::vm::vm_stats_regex_vm::record_regex_vm_compile(compiled.as_ref().err().copied());
            compiled.ok().map(Arc::new)
        })
        .as_ref()
}

/// The program one candidate of a proto runs as over the subject `chars`:
/// its own, or for a whole-`:m` candidate the mark-stripped one over a subject
/// without marks and the markless one ([`RxProgram::markless`]) otherwise.
/// `None` for a `:m` candidate the markless compile does not cover, and for a
/// pattern with no program.
// Cost: O(1) once compiled (and once the target's stripped view exists); the
// first call strips and compiles, O(t), t = tokens.
pub(super) fn candidate_program_for(
    pattern: &RegexPattern,
    chars: &[char],
) -> Option<Arc<RxProgram>> {
    if !pattern.ignore_mark {
        return program_for(pattern).cloned();
    }
    let stripped = super::super::regex_helpers::strip_marks_keep_exact_or_all(pattern);
    if super::rx_call::subject_has_no_marks(chars) {
        program_for(&stripped).cloned()
    } else {
        markless_program_for(&stripped).cloned()
    }
}

/// Whether [`candidate_program_for`] has a program for `pattern` over every
/// subject, so a call can run it as a frame.
// Cost: as `candidate_program_for`.
pub(super) fn candidate_runs_as_frame(pattern: &RegexPattern) -> bool {
    if !pattern.ignore_mark {
        return program_for(pattern).is_some();
    }
    let stripped = super::super::regex_helpers::strip_marks_keep_exact_or_all(pattern);
    program_for(&stripped).is_some() && markless_program_for(&stripped).is_some()
}

/// The subject a `:m` match maps its stripped positions over: the published
/// match target, or, for a match outside any (an internal caller's), one built
/// from `chars`.
// Cost: O(1) with a published target; else O(n), n = the chars.
fn ignoremark_target(chars: &[char]) -> crate::value::regex_caps::MatchTarget {
    super::super::regex_helpers::current_match_target()
        .unwrap_or_else(|| crate::value::regex_caps::MatchTarget::from_chars(chars))
}

/// `pattern`'s program, or — for a pattern the compiler declines, which no
/// pattern of the suites does (ADR-0135 D7) — an error raised for the match,
/// naming why (`X::NYI`-style: the construct is not implemented).
// Cost: O(1) after the pattern's first compile.
pub(super) fn program_or_raise(pattern: &RegexPattern) -> Option<Arc<RxProgram>> {
    if let Some(program) = program_for(pattern) {
        return Some(Arc::clone(program));
    }
    let why = rx_compile::compile(pattern).err().unwrap_or("declined");
    let err = crate::value::RuntimeError::new(format!(
        "This regex construct is not implemented by the regex engine ({why})"
    ));
    crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|e| {
        e.borrow_mut().get_or_insert(err);
    });
    None
}

/// The `:my` lexicals of a regex as a nested run of a part of it left them.
pub(super) type LexicalsLeft = Option<Arc<crate::value::regex_caps::RegexVarMap>>;

impl Interpreter {
    /// The first (highest-priority) match of `pattern` at `start`.
    // Cost: the match itself.
    pub(in crate::runtime::regex) fn rx_match_first(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        start: usize,
        pkg: Symbol,
    ) -> Option<(usize, RegexCaptures)> {
        self.rx_match_first_in(pattern, chars, start, pkg, true)
    }

    /// The end of [`Self::rx_match_first`] for a pattern whose program is
    /// straight (`RxProgram::straight`), answered by its atoms without the
    /// run: `Some(end)` as that call's end, the inner `None` for no match. The
    /// outer `None` when the pattern is not one this answers (not compiled
    /// straight, `:m`, or matched while an LTM prefix is measured), and the
    /// caller makes the call instead.
    // Cost: O(k) on ASCII text, k = the pattern's atoms, as `rx_straight_end`.
    pub(in crate::runtime::regex) fn rx_match_straight_end(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        start: usize,
        pkg: Symbol,
    ) -> Option<Option<usize>> {
        if pattern.ignore_mark
            || super::super::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get)
        {
            return None;
        }
        let program = program_for(pattern).filter(|p| p.straight)?;
        Some(self.rx_straight_end(program, chars, start, pkg))
    }

    /// [`Self::rx_match_first`] for the position-only matcher
    /// (`regex_match_end_from_in_pkg`), which treats a code atom as an inert
    /// zero-width pass: it probes a pattern without running the user's code.
    // Cost: the match itself.
    pub(in crate::runtime::regex) fn rx_match_first_no_code(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        start: usize,
        pkg: Symbol,
    ) -> Option<(usize, RegexCaptures)> {
        self.rx_match_first_in(pattern, chars, start, pkg, false)
    }

    fn rx_match_first_in(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        start: usize,
        pkg: Symbol,
        allow_code: bool,
    ) -> Option<(usize, RegexCaptures)> {
        if super::super::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get) {
            return self
                .rx_ltm_measured_ends(pattern, chars, start, pkg)
                .into_iter()
                .next();
        }
        if pattern.ignore_mark {
            return self.rx_match_ignoremark(pattern, chars, start, pkg, allow_code);
        }
        let program = program_or_raise(pattern)?;
        crate::vm::vm_stats_regex_vm::record_regex_vm_run();
        self.rx_run_first(&program, chars, start, pkg, allow_code)
    }

    /// The first match of `program` at `start`; without `allow_code`, its code
    /// atoms are inert zero-width passes.
    // Cost: the match itself.
    fn rx_run_first(
        &mut self,
        program: &RxProgram,
        chars: &[char],
        start: usize,
        pkg: Symbol,
        allow_code: bool,
    ) -> Option<(usize, RegexCaptures)> {
        let inert = !allow_code && program.has_code;
        let saved =
            inert.then(|| super::super::regex_helpers::CODE_ATOMS_INERT.with(|f| f.replace(true)));
        let result = self.rx_run(program, chars, start, pkg, None);
        if let Some(saved) = saved {
            super::super::regex_helpers::CODE_ATOMS_INERT.with(|f| f.set(saved));
        }
        result
    }

    /// A match made while an LTM prefix is measured (ADR-0125): no code runs
    /// and nothing is captured, so the pattern is measured by its own NFA,
    /// whose fate is the enclosing measurement's. Its ends, longest first.
    // Cost: the NFA run, O(n * t), n = positions reached, t = threads.
    fn rx_ltm_measured_ends(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        start: usize,
        pkg: Symbol,
    ) -> Vec<(usize, RegexCaptures)> {
        let nfa = self.ltm_nfa_for(pattern, pkg, false);
        let run = nfa.run(self, chars, start, &[], pkg);
        if let Some(fate) = run.fate {
            super::super::regex_ltm_fate::ltm_record_fate(fate);
        }
        let mut ends = run.ends;
        ends.sort_unstable_by(|a, b| b.cmp(a));
        ends.dedup();
        ends.into_iter()
            .map(|end| (end, RegexCaptures::default()))
            .collect()
    }

    /// A whole-pattern `:m`: the mark-stripped pattern's program over the
    /// subject's stripped view, mapped back (`ignoremark_on_target`).
    // Cost: the stripped match, plus O(c) to map c capture spans back; O(n)
    // more to build the subject of `chars` when none is published, n = its
    // chars.
    fn rx_match_ignoremark(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        start: usize,
        pkg: Symbol,
        allow_code: bool,
    ) -> Option<(usize, RegexCaptures)> {
        if let Some(program) = exact_markless_program(pattern) {
            return self.rx_run_first(&Arc::clone(program), chars, start, pkg, allow_code);
        }
        let target = ignoremark_target(chars);
        let mut run = |interp: &mut Interpreter, stripped: &RegexPattern, chars: &[char]| {
            interp
                .rx_match_first_in(stripped, chars, 0, pkg, allow_code)
                .into_iter()
                .collect()
        };
        self.ignoremark_on_target(pattern, &target, start, &mut run)
            .pop()
    }

    /// [`Self::rx_match_ends`] for a `:m` pattern: the mark-stripped pattern's
    /// ends over the subject's stripped view, mapped back
    /// (`ignoremark_on_target`).
    // Cost: the stripped run, plus O(c) per end to map its c capture spans
    // back; O(n) more to build the subject of `chars` when none is published.
    fn rx_match_ignoremark_ends(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        start: usize,
        pkg: Symbol,
        wanted: EndsWanted,
    ) -> Vec<(usize, RegexCaptures)> {
        if let Some(program) = exact_markless_program(pattern) {
            let program = Arc::clone(program);
            let mut ends = Vec::new();
            let goal = Goal::Ends {
                out: &mut ends,
                wanted,
            };
            self.rx_run_goal(&program, chars, start, pkg, goal);
            return ends;
        }
        let target = ignoremark_target(chars);
        let mut run = |interp: &mut Interpreter, stripped: &RegexPattern, chars: &[char]| {
            interp.rx_match_ends(stripped, chars, 0, pkg, wanted)
        };
        self.ignoremark_on_target(pattern, &target, start, &mut run)
    }

    /// Run `program` at `start`.
    // Cost: O(s) in the steps the backtracking search takes; each op below
    // states its own cost.
    ///
    /// With `end`, only a match ending exactly there counts: the first one in
    /// priority order, as the walk's `regex_match_branch_ending_at` picks it
    /// from the full end list.
    pub(super) fn rx_run(
        &mut self,
        program: &RxProgram,
        chars: &[char],
        start: usize,
        pkg: Symbol,
        end: Option<usize>,
    ) -> Option<(usize, RegexCaptures)> {
        self.rx_run_seeded(program, chars, start, pkg, end, None).ok()
    }

    /// [`Self::rx_run`], with the pattern level starting from `seed` (an
    /// inline level's captures, `rx_levels::inline_level_caps`) instead of
    /// empty: a nested run that is part of the enclosing regex. One that fails
    /// answers what it left in that regex's `:my` lexicals.
    // Cost: as `rx_run`.
    pub(super) fn rx_run_seeded(
        &mut self,
        program: &RxProgram,
        chars: &[char],
        start: usize,
        pkg: Symbol,
        end: Option<usize>,
        seed: Option<RegexCaptures>,
    ) -> Result<(usize, RegexCaptures), LexicalsLeft> {
        let goal = end.map_or(Goal::First, Goal::End);
        self.rx_run_goal_seeded(program, chars, start, pkg, goal, seed)
    }

    fn rx_run_goal(
        &mut self,
        program: &RxProgram,
        chars: &[char],
        start: usize,
        pkg: Symbol,
        goal: Goal<'_>,
    ) -> Option<(usize, RegexCaptures)> {
        self.rx_run_goal_seeded(program, chars, start, pkg, goal, None)
            .ok()
    }

    fn rx_run_goal_seeded(
        &mut self,
        program: &RxProgram,
        chars: &[char],
        start: usize,
        pkg: Symbol,
        goal: Goal<'_>,
        seed: Option<RegexCaptures>,
    ) -> Result<(usize, RegexCaptures), LexicalsLeft> {
        let seeded = seed.is_some();
        let _region = crate::profile::enter(crate::profile::Region::Regex);
        let mut scratch = SCRATCH.with(|s| s.borrow_mut().pop()).unwrap_or_default();
        // A program with no call never builds a frame: its loop is compiled
        // without the frame machinery.
        let end = if program.has_call {
            self.rx_run_in::<true>(program, chars, start, pkg, goal, seed, &mut scratch)
        } else {
            self.rx_run_in::<false>(program, chars, start, pkg, goal, seed, &mut scratch)
        };
        let result = match end {
            Some(end) => Ok((end, scratch.levels.take_top())),
            None if seeded => Err(scratch.levels.lexicals_left()),
            None => Err(None),
        };
        SCRATCH.with(|s| s.borrow_mut().push(scratch));
        result
    }

    /// Every end of `pattern` at `start`, highest priority first: all of them
    /// (`:ov`/`:ex`, an alternation branch, a cursor token method), or with
    /// `wanted` (`Grammar.parse`) those up to and including the first that
    /// covers the whole subject, or the first one alone.
    // Cost: O(s) in the steps of the backtracking search, as `rx_run` run to
    // exhaustion (or to the first full match); plus O(c) per end collected,
    // c = its captures.
    pub(in crate::runtime::regex) fn rx_match_ends(
        &mut self,
        pattern: &RegexPattern,
        chars: &[char],
        start: usize,
        pkg: Symbol,
        wanted: EndsWanted,
    ) -> Vec<(usize, RegexCaptures)> {
        if super::super::regex_helpers::LTM_DECLARATIVE_MODE.with(std::cell::Cell::get) {
            return self.rx_ltm_measured_ends(pattern, chars, start, pkg);
        }
        if pattern.ignore_mark {
            return self.rx_match_ignoremark_ends(pattern, chars, start, pkg, wanted);
        }
        let Some(program) = program_or_raise(pattern) else {
            return Vec::new();
        };
        crate::vm::vm_stats_regex_vm::record_regex_vm_run();
        let mut ends = Vec::new();
        let goal = Goal::Ends {
            out: &mut ends,
            wanted,
        };
        self.rx_run_goal(&program, chars, start, pkg, goal);
        ends
    }
}
