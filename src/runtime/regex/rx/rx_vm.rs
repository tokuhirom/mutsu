//! The backtracking loop that runs an [`RxProgram`] (ADR-0135 D2).
//!
//! State: `pc`, `pos`, the capture levels (`rx_levels`: the walk's own
//! `CapStore`s, whose journal restores captures on backtrack), a register
//! arena whose writes go through a second undo trail, and one explicit stack
//! of choice points. A choice point records the capture-journal and
//! register-trail lengths to rewind to, the arena length and the frame it was
//! pushed in (`rx_frame`); a ratchet cut drops choice points only, never trail
//! entries, so an earlier choice point still rewinds correctly.
//!
//! A `<subrule>` call that resolves to a plain compiled rule (`rx_call`)
//! switches the loop to the callee's program in a new frame and capture level;
//! the callee's `Match` is the return, which files the callee's captures as
//! the subrule's own Match straight into the caller's capture level
//! (`file_named_candidate`, the filing the walk's delta builder makes too) and
//! continues the caller.

use std::cell::RefCell;
use std::rc::Rc;
use std::sync::Arc;

use super::super::regex_alias_var_call::InterpCallCase;
use super::super::regex_atom_leaf::VarInterpTarget;
use super::super::regex_grammar_cursor::RuleSelf;
use super::super::regex_helpers::{strip_marks_keep_exact_or_all, strip_marks_pattern};
use super::super::regex_match_delta::group_merge_delta;
use super::super::regex_rule_dispatch::{RuleDispatch, RunningRule};
use super::super::regex_zero_width_iter::zero_width_iter_counts;
use super::rx_call::{CallTarget, ResolvedCall, subject_has_no_marks};
use super::rx_entry::{
    Goal, Scratch, candidate_program_for, markless_program_for, program_for,
};
use super::rx_frame::{Choice, FMark, Frame, FrameId, MAX_FRAME_DEPTH, Mark, ProtoChoice};
use super::rx_scope::{UNDO_ENTER, UNDO_EXIT};
use super::{RxOp, RxProgram};
use crate::runtime::Interpreter;
use crate::runtime::regex_types::{RegexAtom, RegexCaptures, RegexQuant};
use crate::symbol::Symbol;
use crate::value::Value;

/// The program the loop is executing: the one the run started with, or the
/// callee of the current frame.
enum Cur<'a> {
    Root(&'a RxProgram),
    Callee(Arc<RxProgram>),
}

impl Cur<'_> {
    #[inline]
    fn get(&self) -> &RxProgram {
        match self {
            Cur::Root(p) => p,
            Cur::Callee(p) => p,
        }
    }
}

impl Interpreter {
    /// Run `root` at `start` over `scratch`, answering the end of the match
    /// `goal` asks for. A `Goal::First` / `Goal::End` match leaves its
    /// captures in `scratch.levels`' pattern level, for a caller that wants
    /// them to move out with `Levels::take_top`; a span-only caller never
    /// touches them and the next run resets them.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn rx_run_in<const FRAMES: bool>(
        &mut self,
        root: &RxProgram,
        chars: &[char],
        start: usize,
        root_pkg: Symbol,
        mut goal: Goal<'_>,
        seed: Option<RegexCaptures>,
        scratch: &mut Scratch,
    ) -> Option<usize> {
        // The closure scopes this run installs (`rx_scope`).
        let mut scopes = super::rx_scope::Scopes::default();
        let Scratch {
            regs,
            reg_trail,
            stack,
            fmarks,
            frames,
            proto_rank,
            ends,
            levels,
            ltm_order,
            ltm_memo,
            first_run,
        } = scratch;
        // The memo is the subject's: a new run may be over another.
        ltm_memo.clear();
        // Guarded clears: this prologue runs once per admitted start, and a
        // run that took no choice point leaves these empty.
        regs.clear();
        regs.resize(root.nregs, 0);
        reg_trail.clear();
        if !stack.is_empty() {
            stack.clear();
        }
        // Only a frame-running loop fills these, and it empties them on exit.
        if FRAMES {
            fmarks.clear();
            frames.clear();
        } else {
            debug_assert!(fmarks.is_empty() && frames.is_empty());
        }
        ends.clear();
        levels.reset(start);
        if let Some(seed) = seed {
            levels.seed(seed);
        }
        let mut cur = Cur::Root(root);
        let mut frame: Option<FrameId> = None;
        // The grammar instance the run's own pattern owns, as `Frame::cursor` is
        // the callee's (#9803). Filed on the result at the pattern's `Match`.
        let root_cursor: RefCell<Option<Value>> = RefCell::new(None);
        // The built invocant of `.parse`'s start rule, when this run is the
        // start rule's own (#10848): its root frame's code blocks run on it.
        let root_rule = self.regex_state.take_rx_start_rule();
        let root_dispatch = match &root_rule {
            Some(rule) if root.redispatches => {
                Some(RefCell::new(RuleDispatch::Called(rule.args.clone())))
            }
            _ => None,
        };
        // The register window and package of the frame being run.
        let mut base = 0usize;
        let mut pkg = root_pkg;
        let mut pc = 0u32;
        let mut pos = start;
        // The package the running rule's code runs in: the one declaring it.
        macro_rules! code_package {
            () => {
                match frame {
                    Some(f) => frames[f as usize].owner_pkg,
                    None => root_rule.as_ref().map(|rule| rule.code_package),
                }
            };
        }
        // The name of the running rule, for the scope its code closes over
        // (#13915) and the parameters it binds.
        macro_rules! running_rule {
            () => {
                match frame {
                    Some(fi) if FRAMES => {
                        let f = &frames[fi as usize];
                        let caller: &RxProgram = match f.parent {
                            Some(p) => &frames[p as usize].program,
                            None => root,
                        };
                        match &caller.atoms[f.site as usize] {
                            RegexAtom::Named(site) if !f.interp => {
                                Some(f.called.as_deref().unwrap_or(site).spec().lookup_sym)
                            }
                            _ => None,
                        }
                    }
                    _ => root_rule.as_ref().map(|rule| rule.name),
                }
            };
        }
        macro_rules! reg {
            ($r:expr) => {
                regs[base + $r as usize]
            };
        }
        macro_rules! set_reg {
            ($r:expr, $v:expr) => {{
                let i = base + $r as usize;
                reg_trail.push((i, regs[i]));
                regs[i] = $v;
            }};
        }
        // The run's own pattern matched: its captures, with the grammar instance
        // it owns when a method it called wrote to one.
        macro_rules! root_snapshot {
            () => {{
                let mut snap = levels.top().snapshot();
                if FRAMES && let Some(cursor) = root_cursor.borrow().as_ref() {
                    snap.set_cursor(cursor.clone());
                }
                snap
            }};
        }
        // A match that ends the run leaves its captures in the pattern level,
        // for the caller that wants them to move out (`Levels::take_top`):
        // file the grammar instance the run's own pattern owns on them first.
        macro_rules! root_file_cursor {
            () => {{
                if FRAMES && let Some(cursor) = root_cursor.borrow().as_ref() {
                    levels.set_top_cursor(cursor.clone());
                }
            }};
        }
        // What a choice point pushed now rewinds to.
        macro_rules! mark {
            () => {
                Mark {
                    cap: levels.mark(),
                    reg: reg_trail.len(),
                }
            };
        }
        // Push a choice point, with the frame state it restores when it is
        // pushed while a callee (or its register window) is live.
        macro_rules! push_choice {
            ($choice:expr) => {{
                let choice = $choice;
                // A frame that returned leaving choice points behind is still in
                // the arena; its window may be empty (a callee with no
                // registers), so the arena length is checked, not just the
                // register arena's.
                if FRAMES && (frame.is_some() || regs.len() != root.nregs || !frames.is_empty()) {
                    fmarks.push(FMark {
                        at: stack.len(),
                        regs_len: regs.len(),
                        frames_len: frames.len(),
                        frame,
                    });
                }
                stack.push(choice);
            }};
        }
        // Drop the choice points above height `$n`, and their frame state.
        macro_rules! truncate_stack {
            ($n:expr) => {{
                let n: usize = $n;
                stack.truncate(n);
                if FRAMES {
                    while fmarks.last().is_some_and(|m| m.at >= n) {
                        fmarks.pop();
                    }
                }
            }};
        }
        // Enter the highest-priority of `cands` (lowest priority first); the
        // rest wait on the stack as one choice point resuming at `pc`.
        macro_rules! enter_cands {
            ($cands:expr) => {{
                let cands: Vec<(usize, RegexCaptures)> = $cands;
                if let Some((end, delta)) = cands.last().cloned() {
                    let left = cands.len() - 1;
                    if left > 0 {
                        push_choice!(Choice::Cands {
                            pc,
                            cands: Rc::new(cands),
                            left,
                            mark: mark!(),
                        });
                    }
                    levels.edit(|s| s.merge_delta(delta));
                    pos = end;
                    true
                } else {
                    false
                }
            }};
        }
        // Enter a callee with a register window and capture level; return to `$ret_pc`.
        macro_rules! enter_frame {
            ($callee:expr, $packages:expr, $atom:expr, $entry:expr, $ret_pc:expr,
             $commit:expr, $stack_base:expr, $proto:expr, $window:expr, $interp:expr,
             $called:expr) => {
                enter_frame!($callee, $packages, $atom, $entry, $ret_pc, $commit,
                    $stack_base, $proto, $window, None, $interp, $called)
            };
            ($callee:expr, $packages:expr, $atom:expr, $entry:expr, $ret_pc:expr,
             $commit:expr, $stack_base:expr, $proto:expr, $window:expr, $cand_window:expr,
             $interp:expr, $called:expr) => {{
                let callee: Arc<RxProgram> = $callee;
                let (callee_pkg, owner_pkg): (Symbol, Option<Symbol>) = $packages;
                let entry: usize = $entry;
                // With no choice point left nothing can rewind, so the undo
                // trails start over: a run of ratcheted calls stays flat.
                if stack.is_empty() {
                    reg_trail.clear();
                    levels.clear_journal();
                }
                let (journal_base, trail_base) = (levels.mark(), reg_trail.len());
                let new_base = regs.len();
                regs.resize(new_base + callee.nregs, 0);
                levels.open(entry, false);
                let depth = frame.map_or(0, |f| frames[f as usize].depth) + 1;
                frames.push(Frame {
                    parent: frame,
                    program: Arc::clone(&callee),
                    pkg: callee_pkg,
                    owner_pkg,
                    base: new_base,
                    ret_pc: $ret_pc,
                    entry_pos: entry,
                    site: $atom,
                    called: $called,
                    commit: $commit,
                    stack_base: $stack_base,
                    journal_base,
                    trail_base,
                    ends_base: ends.len(),
                    proto: $proto,
                    depth,
                    cursor: RefCell::new(None),
                    dispatch: None,
                    window: $window,
                    cand_window: $cand_window,
                    interp: $interp,
                });
                frame = Some((frames.len() - 1) as FrameId);
                cur = Cur::Callee(callee);
                base = new_base;
                pkg = callee_pkg;
                pc = 0;
                pos = entry;
            }};
        }
        // The `self` the code of the op about to run sees: the start rule's
        // built invocant in the run's own pattern, else a cursor where the
        // rule was entered.
        macro_rules! publish_rule_self {
            () => {
                self.regex_state
                    .publish_rule_self(match if FRAMES { frame } else { None } {
                        Some(f) => {
                            let called = &frames[f as usize];
                            RuleSelf::EnteredAt {
                                from: called
                                    .parent
                                    .map_or(start, |p| frames[p as usize].entry_pos),
                                pos: called.entry_pos,
                            }
                        }
                        None => match root_rule.as_ref().map(|rule| &rule.invocant) {
                            Some(invocant) => RuleSelf::Start(invocant.clone()),
                            None => RuleSelf::EnteredAt { from: start, pos: start },
                        },
                    })
            };
        }
        // Run `$op`, which runs code of the running rule, with the dispatcher of
        // the rule's invocation lent to it.
        macro_rules! with_rule_dispatch {
            ($program:expr, $op:expr) => {{
                let called = if FRAMES { frame } else { None }.map(|f| &frames[f as usize]);
                let slot = if !$program.redispatches {
                    None
                } else {
                    match called {
                        Some(f) => f.dispatch.as_deref(),
                        None => root_dispatch.as_ref(),
                    }
                };
                match slot {
                    None => $op,
                    Some(slot) => {
                        let rule = RunningRule {
                            name: running_rule!(),
                            sym: called
                                .and_then(|f| f.proto.as_ref())
                                .and_then(|(cands, idx)| cands[*idx].3.as_deref()),
                            owner: code_package!(),
                            grammar: pkg,
                            entry: called.map_or(start, |f| f.entry_pos),
                        };
                        self.lend_rule_dispatch(&mut slot.borrow_mut(), rule, chars);
                        let result = $op;
                        self.reclaim_rule_dispatch(&mut slot.borrow_mut());
                        result
                    }
                }
            }};
        }
        // Keep the arguments of the call that has just entered a frame, when its
        // code may redispatch.
        macro_rules! keep_call_args {
            ($args:expr) => {
                if let Some(entered) = frames.last_mut()
                    && entered.program.redispatches
                {
                    let args: Vec<crate::value::Value> = $args;
                    entered.dispatch = Some(Box::new(RefCell::new(RuleDispatch::Called(args))));
                }
            };
        }
        // A proto candidate's own `:my $*x` window (#20742), installed once the
        // call's ranking choice point is pushed, so rewinding to that choice
        // point uninstalls it before the next candidate installs its own.
        macro_rules! cand_window {
            ($site:expr, $cands:expr, $idx:expr, $entry:expr) => {{
                let sym = $cands[$idx].3.as_deref();
                match self.rx_candidate_window($site, sym, (chars, $entry, pkg)) {
                    Some(w) => {
                        let k = self.rx_window_adopt(&mut scopes, w);
                        reg_trail.push((UNDO_ENTER, k));
                        Some(k)
                    }
                    None => None,
                }
            }};
        }
        let result = 'run: loop {
            // The program is fixed until the loop switches frames, which
            // every such site does by `continue 'run`: the dispatch below
            // reads `program` directly, as a loop without calls would.
            let program = cur.get();
            loop {
                let ok = match program.ops[pc as usize] {
                    // Cost: O(1) on the ASCII fast path, else O(g), g = the
                    // grapheme's length at `pos`.
                    RxOp::Atom(i) => match self.rx_atom_at(program, i as usize, chars, pos, pkg) {
                        Some(next) => {
                            pos = next;
                            pc += 1;
                            true
                        }
                        None => false,
                    },
                    // Cost: O(k·g), k = the iterations matched (each given back at
                    // most once, O(1) per give-back).
                    RxOp::AtomRun {
                        atom,
                        min,
                        max,
                        possessive,
                    } => {
                        // `ends[run + c]` is where the cursor stands after `c`
                        // iterations, so count 0 is the run's own start.
                        let run = ends.len();
                        ends.push(pos);
                        let (n, plain) =
                            self.rx_atom_run_plain(program, atom as usize, chars, pos, max, pkg, ends);
                        if pc == program.lead_pc && run == 0 {
                            *first_run = (ends[run + n as usize], n);
                        }
                        if n < min {
                            ends.truncate(run);
                            false
                        } else {
                            pos = ends[run + n as usize];
                            // Give back counts n-1 down to min, less the top
                            // ones the next one-grapheme atom provably
                            // rejects (they fail at once). Closing a capture
                            // or filing an alias in between neither consumes
                            // nor fails, so the atom after them is the one
                            // tested at the same position (`(\w+) '='`).
                            let top = if possessive || n == min {
                                None
                            } else if let Some(next) = super::rx_atom::next_atom_after_run(program, pc) {
                                self.rx_run_giveback_top(
                                    program,
                                    atom as usize,
                                    plain,
                                    next,
                                    chars,
                                    &ends[run..],
                                    min as usize,
                                    n as usize,
                                    pkg,
                                )
                            } else {
                                Some(n as usize - 1)
                            };
                            match top {
                                None => ends.truncate(run),
                                Some(top) => push_choice!(Choice::Run {
                                    pc: pc + 1,
                                    base: run,
                                    lo: run + min as usize,
                                    hi: run + top + 1,
                                    mark: mark!(),
                                }),
                            }
                            pc += 1;
                            true
                        }
                    }
                    // Cost: O(w), w = the whitespace run at `pos` (`ws_rule_end`).
                    RxOp::Ws => match self.rx_ws_at(chars, pos, pkg) {
                        Some(next) => {
                            pos = next;
                            pc += 1;
                            true
                        }
                        None => false,
                    },
                    // Cost: O(1) for every assertion Slice A compiles.
                    // A markless program decides it on the mark-stripped view
                    // (`MarklessView`): O(1) more for the published target,
                    // O(n) to strip any other subject.
                    RxOp::Assert(i) => {
                        let atom = &program.atoms[i as usize];
                        let ic = program.atom_ic[i as usize];
                        let hit = if program.markless {
                            let view = super::rx_ltm::MarklessView::of(chars);
                            self.regex_match_atom_in_pkg(atom, view.chars(), view.at(pos), pkg, ic)
                                .is_some()
                        } else {
                            self.regex_match_atom_in_pkg(atom, chars, pos, pkg, ic).is_some()
                        };
                        pc += 1;
                        hit
                    }
                    // Cost: O(1).
                    RxOp::AssertStart => {
                        pc += 1;
                        pos == 0
                    }
                    // Cost: O(1).
                    RxOp::AssertEnd => {
                        pc += 1;
                        pos == chars.len()
                    }
                    // Cost: O(1) amortized.
                    RxOp::Split { prefer, alt } => {
                        push_choice!(Choice::At {
                            pc: alt,
                            pos,
                            mark: mark!(),
                        });
                        pc = prefer;
                        true
                    }
                    // Cost: O(b·m + b log b), b = the branches, m = one LTM
                    // measurement (`rx_ltm_order`); O(b) choice points pushed.
                    RxOp::LtmAlt(t) => {
                        let table = &program.ltm_alts[t as usize];
                        self.rx_ltm_order(program, table, (chars, pos), pkg, ltm_order, ltm_memo);
                        // Lower-ranked branches wait on the stack, the next-best
                        // on top; the best one is entered now.
                        // None at all: no branch can match here.
                        if let Some(&(best, _)) = ltm_order.first() {
                            for &(i, _) in ltm_order[1..].iter().rev() {
                                push_choice!(Choice::At {
                                    pc: table.pcs[i],
                                    pos,
                                    mark: mark!(),
                                });
                            }
                            pc = table.pcs[best];
                            true
                        } else {
                            false
                        }
                    }
                    // Cost: O(n + r) plus code run, n = subject length, r = result length;
                    // then O(w) to enter the yielded pattern, w = its registers. Outside
                    // a frame, compute all ends up front and add O(c) per candidate's
                    // captures. A plain `$x` costs O(r).
                    RxOp::InterpEnds(i) => 'interp: {
                        // The scope an aliased value (`<y=$rx>`) runs in.
                        let mut value_scope = None;
                        let parsed = match &program.atoms[i as usize] {
                            RegexAtom::CodeInterp {
                                code,
                                list,
                                as_regex,
                                markless,
                            } => {
                                publish_rule_self!();
                                let rule = running_rule!();
                                with_rule_dispatch!(program, self.with_rule_self(code, chars, pos, pkg, |interp| {
                                interp.with_rule_lexicals(levels.top().caps(), rule, pkg, |interp| interp.regex_code_interp_parsed(
                                    code,
                                    *list,
                                    *as_regex,
                                    chars,
                                    levels.top().caps(),
                                    (
                                        InterpCallCase {
                                            ignore_case: program.atom_ic[i as usize],
                                            ignore_mark: *markless,
                                        },
                                        code_package!(),
                                    ),
                                ))
                            }))
                            }
                            RegexAtom::ClosureInterpolation { code, body, markless } => {
                                let (package, rule) = (code_package!(), running_rule!());
                                let caps = levels.top().caps();
                                with_rule_dispatch!(program, self.with_rule_lexicals(caps, rule, pkg, |interp| {
                                    interp.in_rule_package(package, pkg, |interp| {
                                        interp.regex_closure_interp_parsed(
                                            code,
                                            body.as_ref(),
                                            chars,
                                            pos,
                                            caps,
                                            InterpCallCase {
                                                ignore_case: program.atom_ic[i as usize],
                                                ignore_mark: *markless,
                                            },
                                        )
                                    })
                                }))
                            }
                            RegexAtom::Named(name) if name.spec().alias_case.is_some() => {
                                let (package, rule) = (code_package!(), running_rule!());
                                let caps = levels.top().caps();
                                let value = self.with_rule_lexicals(caps, rule, pkg, |interp| {
                                    interp.in_rule_package(package, pkg, |interp| {
                                        interp.aliased_value_pattern(
                                            name.spec(),
                                            chars,
                                            pos,
                                            caps,
                                            program.atom_ic[i as usize],
                                        )
                                    })
                                });
                                value.map(|(parsed, scope)| {
                                    value_scope = scope;
                                    parsed
                                })
                            }
                            atom @ (RegexAtom::VarInterp(name)
                            | RegexAtom::VarInterpMarkless(name)
                            | RegexAtom::VarAssertion(name)) => {
                                let declared = code_package!().filter(|declared| *declared != pkg);
                                let rule = declared.and_then(|_| running_rule!());
                                let caps = levels.top().caps();
                                let target = self.with_rule_variables(declared, (rule, pkg), caps, |interp| {
                                    interp.with_object_texts(|interp| interp.var_interp_target(
                                        name,
                                        matches!(atom, RegexAtom::VarAssertion(_)),
                                        caps,
                                        chars,
                                        pos,
                                        (
                                            program.atom_ic[i as usize],
                                            program.markless
                                                || matches!(atom, RegexAtom::VarInterpMarkless(_)),
                                        ),
                                    ))
                                });
                                match target {
                                VarInterpTarget::End(end) => {
                                    pc += 1;
                                    break 'interp match end {
                                        Some(end) => {
                                            pos = end;
                                            true
                                        }
                                        None => false,
                                    };
                                }
                                VarInterpTarget::Pattern(parsed) => Some(parsed),
                            }
},
                            _ => {
                                debug_assert!(false, "an InterpEnds op names an interpolation");
                                break 'run None;
                            }
                        };
                        pc += 1;
                        match parsed {
                            None => false,
                            // The yielded pattern runs as a frame of its own,
                            // resumed on demand as rakudo's interpolated regex
                            // is: code in it runs only on the paths the match
                            // takes. Its return merges its captures here as a
                            // group's (`Frame::interp`).
                            Some(_) if FRAMES
                                && frame.is_some_and(|f| {
                                    frames[f as usize].depth >= MAX_FRAME_DEPTH
                                }) =>
                            {
                                false
                            }
                            Some(parsed) => match if program.markless {
                                // Over a subject with marks the pattern compares
                                // bases, like the rest of this markless run.
                                markless_program_for(&strip_marks_pattern(&parsed)).cloned()
                            } else {
                                program_for(&parsed).cloned()
                            } {
                                Some(callee) if FRAMES => {
                                    let stack_base = stack.len();
                                    let window = value_scope.map(|scope| {
                                        let k = self.rx_scope_enter(&mut scopes, &scope);
                                        reg_trail.push((UNDO_ENTER, k));
                                        k
                                    });
                                    enter_frame!(
                                        callee,
                                        (pkg, code_package!()),
                                        i,
                                        pos,
                                        pc,
                                        false,
                                        stack_base,
                                        None,
                                        window,
                                        true,
                                        None
                                    );
                                    continue 'run;
                                }
                                _ => {
                                    let parsed = super::super::regex_code_interp::scoped_interpolation(
                                        parsed,
                                        value_scope,
                                    );
                                    let mut cands = self
                                        .regex_code_interp_pattern_ends(&parsed, chars, pos, pkg);
                                    if let RegexAtom::Named(name) = &program.atoms[i as usize] {
                                        for (end, delta) in &mut cands {
                                            *delta = self
                                                .build_named_candidate_from_inner(
                                                    *end,
                                                    std::mem::take(delta),
                                                    pos,
                                                    name.spec(),
                                                    None,
                                                )
                                                .1;
                                        }
                                    }
                                    enter_cands!(cands)
                                }
                            },
                        }
                    }
                    // Cost: O(b), b = the scope's bindings (`rx_scope_enter`).
                    RxOp::ScopeEnter { atom, slot } => {
                        let RegexAtom::CaptureIsolatedGroupScoped(_, scope) =
                            &program.atoms[atom as usize]
                        else {
                            debug_assert!(false, "a ScopeEnter op names a scoped group");
                            break 'run None;
                        };
                        let k = self.rx_scope_enter(&mut scopes, scope);
                        set_reg!(slot, k);
                        reg_trail.push((super::rx_scope::UNDO_ENTER, k));
                        pc += 1;
                        true
                    }
                    // Cost: O(b), b = the scope's bindings (`rx_scope_exit`).
                    RxOp::ScopeExit { slot } => {
                        let k = reg!(slot);
                        self.rx_scope_exit(&mut scopes, k);
                        reg_trail.push((super::rx_scope::UNDO_EXIT, k));
                        pc += 1;
                        true
                    }
                    // Cost: one all-ends run of the body over the stripped subject
                    // (`regex_match_ends_from_caps_in_pkg`), O(e) to map its e ends
                    // back, then O(c) per candidate entered, c = the captures it adds.
                    RxOp::GroupEnds(i) => {
                        let RegexAtom::Group(body) = &program.atoms[i as usize] else {
                            debug_assert!(false, "a GroupEnds op names a Group atom");
                            break 'run None;
                        };
                        // The body runs as a frame of its own over the original
                        // subject, entering its ends lazily as rakudo does (code in
                        // it runs only on the paths taken): as compiled over a
                        // mark-free subject, as its markless compile over one with
                        // marks. Its return merges its captures as a group's.
                        // A mark-exact level in the body (`[:!m á]`) stays as
                        // written, so it compares the subject's marks (#18847).
                        if FRAMES {
                            let stripped = strip_marks_keep_exact_or_all(body);
                            let callee = if subject_has_no_marks(chars) {
                                program_for(&stripped)
                            } else {
                                markless_program_for(&stripped)
                            };
                            if let Some(callee) = callee {
                                let stack_base = stack.len();
                                pc += 1;
                                enter_frame!(
                                    Arc::clone(callee),
                                    (pkg, code_package!()),
                                    i,
                                    pos,
                                    pc,
                                    false,
                                    stack_base,
                                    None,
                                    None,
                                    false,
                                    None
                                );
                                continue 'run;
                            }
                        }
                        let mut cands: Vec<(usize, RegexCaptures)> = self
                            .regex_match_ends_from_caps_in_pkg(body, chars, pos, pkg)
                            .into_iter()
                            .map(|(end, inner)| (end, group_merge_delta(inner)))
                            .collect();
                        // The producer's order: lowest priority first.
                        cands.reverse();
                        pc += 1;
                        enter_cands!(cands)
                    }
                    // Cost: O(1) expected to resolve the callee, then O(1) to enter
                    // its frame; an eager call computes the callee's ends up front
                    // (`regex_lr_seed`) and costs O(c) per candidate entered, c = the
                    // captures it adds;
                    // the first call in a frame that runs a grammar method also creates
                    // the frame's cursor, O(a), a = the grammar's attributes.
                    // The callee's own ops state their costs.
                    RxOp::Call { atom, commit } => 'call: {
                        if !FRAMES {
                            debug_assert!(false, "a program without frames has no Call op");
                            break 'run None;
                        }
                        let RegexAtom::Named(declared) = &program.atoms[atom as usize] else {
                            debug_assert!(false, "a Call op names a `<subrule>` atom");
                            break 'run None;
                        };
                        // `<::(EXPR)>` names its rule where the cursor reaches the
                        // call; from here the call is one of that rule, a frame
                        // like any other, filed under the computed name.
                        let called = if declared.spec().lookup_name == "::" {
                            match self.rx_symbolic_called(declared, levels.top().caps()) {
                                Some(called) => Some(Rc::new(called)),
                                None => break 'call false,
                            }
                        } else {
                            None
                        };
                        let name: &crate::runtime::regex_types::NamedAtom = called.as_deref().unwrap_or(declared);
                        let ic = program.atom_ic[atom as usize];
                        // `None`: an argument failed to evaluate, or the plan knows no
                        // candidate of the proto begins here, so no match.
                        // A computed name has no fixed callee to plan.
                        let site = if called.is_none() {
                            super::rx_call_plan::site_of(program.call_site_base, atom)
                        } else {
                            None
                        };
                        if !name.spec().arg_exprs.is_empty() {
                            publish_rule_self!();
                        }
                        match with_rule_dispatch!(program, self.rx_call_resolve(name, site, pkg, levels.top().caps(), chars, pos)) {
                            None => false,
                            Some(ResolvedCall {
                                verdict,
                                args: call_args,
                                given,
                                window,
                            }) => {
                                // A frame's binding window: rewinding past the
                                // call uninstalls it (`rx_scope`). An eager
                                // evaluation installs its own around itself.
                                let (window, lr_window) = if matches!(
                                    verdict,
                                    CallTarget::Eager(..)
                                        | CallTarget::Wrapped
                                        | CallTarget::CustomHow(_)
                                ) {
                                    (None, window)
                                } else {
                                    let window = window.map(|window| {
                                        let k = self.rx_window_adopt(&mut scopes, window);
                                        reg_trail.push((UNDO_ENTER, k));
                                        k
                                    });
                                    (window, None)
                                };
                                match verdict {
                                    target @ (CallTarget::Eager(..)
                                    | CallTarget::Wrapped
                                    | CallTarget::CustomHow(_)) => {
                                        let computed;
                                        let site_atom = match &called {
                                            Some(called) => {
                                                computed = RegexAtom::Named((**called).clone());
                                                &computed
                                            }
                                            None => &program.atoms[atom as usize],
                                        };
                                        let mut ends = self.rx_eager_call_ends(
                                            site_atom,
                                            &target,
                                            lr_window,
                                            call_args.as_deref().unwrap_or(&[]),
                                            chars,
                                            pos,
                                            pkg,
                                            (commit, ic),
                                        );
                                        // Ratchet commits to the highest-priority
                                        // end, the last (lowest priority first).
                                        if commit && ends.len() > 1 {
                                            ends.drain(..ends.len() - 1);
                                        }
                                        pc += 1;
                                        enter_cands!(ends)
                                    }
                                    CallTarget::Plain(callee, callee_pkg, owner_pkg) => {
                                        if frame.is_some_and(|f| {
                                            frames[f as usize].depth >= MAX_FRAME_DEPTH
                                        }) {
                                            false
                                        } else {
                                            let stack_base = stack.len();
                                            // A `rule`/`token` callee returns one
                                            // match, whatever this site's ratchet.
                                            let commit = commit || callee.declared_ratchet();
                                            enter_frame!(
                                                callee,
                                                (callee_pkg, Some(owner_pkg)),
                                                atom,
                                                pos,
                                                pc + 1,
                                                commit,
                                                stack_base,
                                                None,
                                                window,
                                                false,
                                                called.clone()
                                            );
                                            keep_call_args!(given.or(call_args).unwrap_or_default());
                                            continue 'run;
                                        }
                                    }
                                    CallTarget::Proto(cands) => {
                                        let given: Option<Rc<[crate::value::Value]>> =
                                            given.or(call_args).map(Rc::from);
                                        self.ltm_rank_proto(
                                            &cands, chars, pos, ltm_order, proto_rank,
                                            Some(&mut *ltm_memo),
                                        );
                                        match proto_rank.first().copied() {
                                            // No candidate can match here.
                                            None => false,
                                            Some(_)
                                                if frame.is_some_and(|f| {
                                                    frames[f as usize].depth >= MAX_FRAME_DEPTH
                                                }) =>
                                            {
                                                false
                                            }
                                            Some(first) => {
                                                // The call is committed to the first ranked
                                                // candidate that matches: its return drops
                                                // the rest of the ranking. Whether the
                                                // candidate keeps only its first end is the
                                                // call site's ratchet, as for any subrule --
                                                // a `regex` caller backtracks into a `regex`
                                                // candidate (`regex TOP { <sep> '9' }` over
                                                // `regex sep:sym<x> { \d* }` matches "129").
                                                let stack_base = stack.len();
                                                if proto_rank.len() > 1 {
                                                    push_choice!(Choice::Proto(Box::new(
                                                        ProtoChoice {
                                                            pc: pc + 1,
                                                            pos,
                                                            atom,
                                                            called: called.clone(),
                                                            cands: Arc::clone(&cands),
                                                            ranked: Rc::from(&proto_rank[..]),
                                                            next: 1,
                                                            mark: mark!(),
                                                            window,
                                                            commit,
                                                            args: given.clone(),
                                                        }
                                                    )));
                                                }
                                                let (parsed, sub_pkg, owner_pkg, _) = &cands[first];
                                                let cand_window = cand_window!(name, cands, first, pos);
                                                let Some(callee) = candidate_program_for(parsed, chars) else {
                                                    debug_assert!(
                                                        false,
                                                        "a proto's candidates compile"
                                                    );
                                                    break 'run None;
                                                };
                                                enter_frame!(
                                                    callee,
                                                    (*sub_pkg, Some(*owner_pkg)),
                                                    atom,
                                                    pos,
                                                    pc + 1,
                                                    commit,
                                                    stack_base,
                                                    Some((Arc::clone(&cands), first)),
                                                    window,
                                                    cand_window,
                                                    false,
                                                    called.clone()
                                                );
                                                keep_call_args!(given.as_deref().unwrap_or_default().to_vec());
                                                continue 'run;
                                            }
                                        }
                                    }
                                    CallTarget::PlainMarkless(..) => {
                                        debug_assert!(false, "rx_call_resolve settles PlainMarkless");
                                        false
                                    }
                                    CallTarget::Single => {
                                        pc += 1;
                                        match self.regex_builtin_named(name.spec(), chars, pos, pkg)
                                        {
                                            Some((end, delta)) => {
                                                levels.edit(|s| s.merge_delta(delta));
                                                pos = end;
                                                true
                                            }
                                            None => false,
                                        }
                                    }
                                    // A grammar method gets this invocation's own
                                    // cursor, not a throwaway one: what it writes to
                                    // its attributes is the Match's (#9803).
                                    CallTarget::Method => {
                                        pc += 1;
                                        let (slot, rule_start) = frame
                                            .map(|f| &frames[f as usize])
                                            .map_or((&root_cursor, start), |f| {
                                                (&f.cursor, f.entry_pos)
                                            });
                                        let cursor = self.rx_cursor_of(slot, chars, rule_start, pkg);
                                        super::super::regex_token_method::clear_last_token_delegate();
                                        match self.regex_grammar_method_end(
                                            &name.spec().lookup_name,
                                            chars,
                                            pos,
                                            pkg,
                                            call_args.as_deref().unwrap_or(&[]),
                                            cursor,
                                        ) {
                                            Some((end, returned_match)) => {
                                                let inner = crate::runtime::regex::regex_grammar_method::grammar_method_captures(
                                                    pos, end, returned_match,
                                                );
                                                let (end, delta) = self
                                                    .build_named_candidate_from_inner(
                                                        end,
                                                        inner,
                                                        pos,
                                                        name.spec(),
                                                        None,
                                                    );
                                                levels.edit(|s| s.merge_delta(delta));
                                                pos = end;
                                                true
                                            }
                                            None => false,
                                        }
                                    }
                                }
                            }
                        }
                    }
                    // Cost: O(1).
                    RxOp::Jmp(to) => {
                        pc = to;
                        true
                    }
                    // Cost: O(1) amortized.
                    RxOp::Mark(r) => {
                        set_reg!(r, pos);
                        pc += 1;
                        true
                    }
                    // Cost: O(1) amortized.
                    RxOp::PosBase(r) => {
                        set_reg!(r, levels.top().caps().positional.len());
                        pc += 1;
                        true
                    }
                    // Cost: O(1) amortized.
                    RxOp::CapMark(r) => {
                        set_reg!(r, levels.top().mark());
                        pc += 1;
                        true
                    }
                    // Cost: O(1) amortized.
                    RxOp::SepBase(r) => {
                        set_reg!(r, levels.collected_len());
                        pc += 1;
                        true
                    }
                    // Cost: O(1) amortized.
                    RxOp::Height(r) => {
                        set_reg!(r, stack.len());
                        pc += 1;
                        true
                    }
                    // Cost: O(k), k = the choice points dropped (each pushed once).
                    RxOp::Cut(r) => {
                        truncate_stack!(reg!(r));
                        pc += 1;
                        true
                    }
                    // Cost: O(1) amortized.
                    RxOp::CtrZero(r) => {
                        set_reg!(r, 0);
                        pc += 1;
                        true
                    }
                    // Cost: O(1) amortized.
                    RxOp::CtrInc(r) => {
                        set_reg!(r, reg!(r) + 1);
                        pc += 1;
                        true
                    }
                    // Cost: O(1) amortized.
                    RxOp::Repeat {
                        ctr,
                        min,
                        max,
                        body,
                        exit,
                        greedy,
                    } => {
                        let n = reg!(ctr);
                        if n < min as usize {
                            pc = body;
                        } else if max != u32::MAX && n >= max as usize {
                            pc = exit;
                        } else {
                            let (first, second) = if greedy { (body, exit) } else { (exit, body) };
                            push_choice!(Choice::At {
                                pc: second,
                                pos,
                                mark: mark!(),
                            });
                            pc = first;
                        }
                        true
                    }
                    // Cost: one run of the count code (`eval_regex_repeat_code`), then
                    // O(1) amortized.
                    RxOp::RepeatCount { tok, min, max } => {
                        let RegexQuant::RepeatCode(code) = &program.toks[tok as usize].quant else {
                            debug_assert!(false, "a RepeatCount op names a `** {{ … }}` token");
                            break 'run None;
                        };
                        pc += 1;
                        match self.eval_regex_repeat_code(code, levels.top().caps()) {
                            Some((lo, hi)) => {
                                set_reg!(min, lo);
                                set_reg!(max, hi.unwrap_or(usize::MAX));
                                true
                            }
                            None => false,
                        }
                    }
                    // Cost: O(1) amortized.
                    RxOp::RepeatDyn {
                        ctr,
                        min,
                        max,
                        body,
                        exit,
                        greedy,
                    } => {
                        let n = reg!(ctr);
                        let (min, max) = (reg!(min), reg!(max));
                        if n < min {
                            pc = body;
                        } else if max != usize::MAX && n >= max {
                            pc = exit;
                        } else {
                            let (first, second) = if greedy { (body, exit) } else { (exit, body) };
                            push_choice!(Choice::At {
                                pc: second,
                                pos,
                                mark: mark!(),
                            });
                            pc = first;
                        }
                        true
                    }
                    // Cost: O(1).
                    RxOp::ZeroIter {
                        ctr,
                        start,
                        min,
                        max,
                    } => {
                        pc += 1;
                        pos != reg!(start)
                            || zero_width_iter_counts(
                                reg!(ctr),
                                min as usize,
                                (max != u32::MAX).then_some(max as usize),
                            )
                    }
                    // Cost: O(1).
                    RxOp::ZeroIterDyn {
                        ctr,
                        start,
                        min,
                        max,
                    } => {
                        pc += 1;
                        let max = reg!(max);
                        pos != reg!(start)
                            || zero_width_iter_counts(
                                reg!(ctr),
                                reg!(min),
                                (max != usize::MAX).then_some(max),
                            )
                    }
                    // Cost: O(1).
                    RxOp::GoalOk { height } => {
                        let at = reg!(height);
                        if let Some(entry) = stack.get_mut(at) {
                            *entry = Choice::Dead;
                        }
                        pc += 1;
                        true
                    }
                    // Cost: O(1).
                    RxOp::Advanced { start } => {
                        pc += 1;
                        pos > reg!(start)
                    }
                    // Cost: O(1).
                    RxOp::AtLeast { ctr, min } => {
                        pc += 1;
                        reg!(ctr) >= min as usize
                    }
                    // Cost: O(1).
                    RxOp::AtLeastReg { ctr, min } => {
                        pc += 1;
                        reg!(ctr) >= reg!(min)
                    }
                    // Cost: O(1).
                    RxOp::AtMostReg { ctr, max } => {
                        pc += 1;
                        reg!(ctr) <= reg!(max)
                    }
                    // Cost: see `rx_temporize`.
                    RxOp::Temporize(i) => {
                        pc += 1;
                        self.regex_state.code_atom_rule = running_rule!();
                        publish_rule_self!();
                        match self.rx_temporize(
                            &mut scopes,
                            &program.atoms[i as usize],
                            (chars, pos),
                            levels,
                            (pkg, code_package!()),
                            frame,
                        ) {
                            Some(()) => true,
                            None => false,
                        }
                    }
                    // Cost: see `rx_capture_op`.
                    op @ (RxOp::OpenCapture
                    | RxOp::OpenInline
                    | RxOp::OpenSepIter { .. }
                    | RxOp::OpenPlainIter { .. }
                    | RxOp::ClosePlainIter
                    | RxOp::OpenIsolated
                    | RxOp::DropCapture
                    | RxOp::CloseCapture { .. }
                    | RxOp::CapAtom(_)
                    | RxOp::Look(_)
                    | RxOp::Code(_)
                    | RxOp::VarDecl(_)
                    | RxOp::Named { .. }
                    | RxOp::HashCap { .. }
                    | RxOp::ZeroArm { .. }
                    | RxOp::QuantNames { .. }
                    | RxOp::Fold { .. }
                    | RxOp::AltTail { .. }
                    | RxOp::Collect { .. }
                    | RxOp::SepEmit { .. }
                    | RxOp::SepNames { .. }
                    | RxOp::GoalEnd { .. }
                    | RxOp::GoalFail { .. }
                    | RxOp::EmptyRange
                    | RxOp::BareTilde
                    | RxOp::ConjTail { .. }) => {
                        pc += 1;
                        if let RxOp::Code(_) = op {
                            self.regex_state.code_atom_rule = running_rule!();
                        }
                        if matches!(op, RxOp::Code(_) | RxOp::VarDecl(_)) {
                            publish_rule_self!();
                        }
                        match with_rule_dispatch!(program, self.rx_capture_op(
                            program,
                            op,
                            &regs[base..],
                            levels,
                            chars,
                            pos,
                            pkg,
                            code_package!(),
                        )) {
                            Some(next) => {
                                pos = next;
                                true
                            }
                            None => false,
                        }
                    }
                    // Cost: O(c), c = this level's captures (one snapshot); in a
                    // callee frame also the one `file_named_candidate` call that
                    // files them as the subrule's Match, O(n) for the n names the
                    // caller's level has filed, the callee's own captures moved,
                    // not copied.
                    RxOp::Match => match if FRAMES { frame } else { None } {
                        None => {
                            if scopes.any_temporized {
                                self.rx_temporized_settle(&mut scopes, None);
                            }
                            match &mut goal {
                            Goal::First => {
                                root_file_cursor!();
                                break 'run Some(pos);
                            }
                            Goal::FirstEnd => break 'run Some(pos),
                            Goal::End(end) => {
                                if pos == *end {
                                    root_file_cursor!();
                                    break 'run Some(pos);
                                }
                                false
                            }
                            // Every end (up to the first that covers the subject): the
                            // match is kept and the run backtracks for the next one.
                            Goal::Ends { out, stop_at_full } => {
                                out.push((pos, root_snapshot!()));
                                if *stop_at_full && pos == chars.len() {
                                    break 'run None;
                                }
                                false
                            }
                            }
                        }
                        Some(fid) => {
                            let fi = fid as usize;
                            // Every path to an end returns, a second path to an
                            // end already returned at included: Rakudo runs the
                            // caller's continuation once per path (#10489).
                            {
                                // A ratcheted call keeps only its first end; a call
                                // that left no choice point in the callee cannot be
                                // resumed either.
                                let (commit, stack_base) =
                                    (frames[fi].commit, frames[fi].stack_base);
                                if commit {
                                    truncate_stack!(stack_base);
                                } else if frames[fi].proto.is_some() {
                                    // A returning proto candidate settles the
                                    // call's choice of candidate: the rest of the
                                    // ranking (its `ProtoChoice`, right at the
                                    // call's height) is given up, while the
                                    // candidate's own choice points above it stay.
                                    let (site, entry_pos) = (frames[fi].site, frames[fi].entry_pos);
                                    if let Some(entry) = stack.get_mut(stack_base)
                                        && matches!(entry, Choice::Proto(p)
                                            if p.atom == site && p.pos == entry_pos)
                                    {
                                        *entry = Choice::Dead;
                                    }
                                }
                                let settled = stack.len() <= stack_base;
                                let f = &frames[fi];
                                let mut inner = if settled {
                                    levels.close_forget(f.journal_base)
                                } else {
                                    levels.close()
                                };
                                // A proto candidate's Match carries its `:sym<…>`.
                                if let Some((cands, idx)) = &f.proto {
                                    inner.set_sym(cands[*idx].3.as_deref().map(Symbol::intern));
                                }
                                // The callee's binding windows, for its action:
                                // a candidate's own declarations shadow the call's.
                                for k in f.cand_window.into_iter().chain(f.window) {
                                    let vars = inner.regex_vars_mut();
                                    for (key, value) in self.rx_window_values(&scopes, k) {
                                        vars.entry(key).or_insert(value);
                                    }
                                }
                                // The grammar instance this invocation owned is
                                // its Match's (#9803).
                                if let Some(cursor) = f.cursor.borrow().as_ref() {
                                    inner.set_cursor(cursor.clone());
                                }
                                let caller: &RxProgram = match f.parent {
                                    Some(p) => &frames[p as usize].program,
                                    None => root,
                                };
                                let site_atom = &caller.atoms[f.site as usize];
                                if f.interp && !matches!(site_atom, RegexAtom::Named(_)) {
                                    // An interpolated pattern is a regex of its
                                    // own: rakudo keeps none of its captures, so
                                    // its level goes with the frame. Under an
                                    // alias (`<y=$x>`) it is filed as a call's.
                                    drop(inner);
                                } else if matches!(&caller.atoms[f.site as usize], RegexAtom::Group(_)) {
                                    // A `[:m …]` group's body: its captures merge
                                    // into the caller's level as a group's.
                                    levels.edit(|s| s.merge_delta(group_merge_delta(inner)));
                                } else {
                                    let RegexAtom::Named(site_name) = &caller.atoms[f.site as usize]
                                    else {
                                        debug_assert!(
                                            false,
                                            "a frame's site is a `<subrule>` atom"
                                        );
                                        break 'run None;
                                    };
                                    let name = f.called.as_deref().unwrap_or(site_name);
                                    // Filed straight into the caller's level, which
                                    // the close above made the innermost one again.
                                    let entry_pos = f.entry_pos;
                                    levels.edit(|s| {
                                        self.file_named_candidate(
                                            s,
                                            pos,
                                            inner,
                                            entry_pos,
                                            name.spec(),
                                            None,
                                        )
                                    });
                                }
                                let (ret_pc, trail_base, window, ends_base, binding, cand_binding) = (
                                    f.ret_pc,
                                    f.trail_base,
                                    f.base,
                                    f.ends_base,
                                    f.window,
                                    f.cand_window,
                                );
                                frame = f.parent;
                                match frame {
                                    Some(p) => {
                                        let p = &frames[p as usize];
                                        cur = Cur::Callee(Arc::clone(&p.program));
                                        base = p.base;
                                        pkg = p.pkg;
                                    }
                                    None => {
                                        cur = Cur::Root(root);
                                        base = 0;
                                        pkg = root_pkg;
                                    }
                                }
                                pc = ret_pc;
                                if settled {
                                    // The callee's window, undo entries, run ends
                                    // and frame (with every frame it called, all
                                    // returned the same way) are unreachable now.
                                    reg_trail.truncate(trail_base);
                                    regs.truncate(window);
                                    ends.truncate(ends_base);
                                    frames.truncate(fi);
                                }
                                // So do the rule's `:temp` statements, which ran
                                // inside its binding window.
                                if scopes.any_temporized {
                                    self.rx_temporized_settle(&mut scopes, Some(fid));
                                }
                                // The callee's binding window ends with it;
                                // backtracking into the callee installs it again.
                                for k in cand_binding.into_iter().chain(binding) {
                                    self.rx_scope_exit(&mut scopes, k);
                                    reg_trail.push((UNDO_EXIT, k));
                                }
                                continue 'run;
                            }
                        }
                    },
                };
                if !ok {
                    // The newest choice point that is still wanted, with the frame
                    // state it was pushed with (none for a run that never called).
                    let (choice, fm) = loop {
                        let Some(choice) = stack.pop() else {
                            break 'run None;
                        };
                        let fm = if FRAMES && fmarks.last().is_some_and(|m| m.at == stack.len()) {
                            fmarks.pop()
                        } else {
                            None
                        };
                        if !matches!(choice, Choice::Dead) {
                            break (choice, fm);
                        }
                    };
                    // Put a partly consumed choice point back where it was.
                    macro_rules! repush {
                        ($choice:expr) => {{
                            if let Some(m) = &fm {
                                fmarks.push(FMark {
                                    at: stack.len(),
                                    regs_len: m.regs_len,
                                    frames_len: m.frames_len,
                                    frame: m.frame,
                                });
                            }
                            stack.push($choice);
                        }};
                    }
                    let mut cand_delta = None;
                    // A proto call's next candidate, entered once the state is back.
                    let mut enter_proto = None;
                    let (to_pc, to_pos, mark) = match choice {
                        Choice::Dead => {
                            debug_assert!(false, "dead choice points are skipped above");
                            break 'run None;
                        }
                        Choice::At { pc, pos, mark } => (pc, pos, mark),
                        Choice::Proto(proto) => {
                            let ProtoChoice {
                                pc,
                                pos,
                                atom,
                                called,
                                cands,
                                ranked,
                                next,
                                mark,
                                window,
                                commit,
                                args,
                            } = *proto;
                            // The call's own height: its entry is popped.
                            let stack_base = stack.len();
                            let idx = ranked[next];
                            if next + 1 < ranked.len() {
                                repush!(Choice::Proto(Box::new(ProtoChoice {
                                    pc,
                                    pos,
                                    atom,
                                    called: called.clone(),
                                    cands: Arc::clone(&cands),
                                    ranked: Rc::clone(&ranked),
                                    next: next + 1,
                                    mark,
                                    window,
                                    commit,
                                    args: args.clone(),
                                })));
                            }
                            enter_proto = Some((
                                atom, pos, pc, cands, idx, stack_base, window, commit, called, args,
                            ));
                            (pc, pos, mark)
                        }
                        Choice::Run {
                            pc,
                            base: run,
                            lo,
                            hi,
                            mark,
                        } => {
                            let at = ends[hi - 1];
                            if hi - 1 > lo {
                                repush!(Choice::Run {
                                    pc,
                                    base: run,
                                    lo,
                                    hi: hi - 1,
                                    mark,
                                });
                            } else {
                                ends.truncate(run);
                            }
                            (pc, at, mark)
                        }
                        Choice::Cands {
                            pc,
                            cands,
                            left,
                            mark,
                        } => {
                            let (end, delta) = cands[left - 1].clone();
                            if left > 1 {
                                repush!(Choice::Cands {
                                    pc,
                                    cands,
                                    left: left - 1,
                                    mark,
                                });
                            }
                            cand_delta = Some(delta);
                            (pc, end, mark)
                        }
                    };
                    levels.rewind(mark.cap);
                    if let Some(delta) = cand_delta {
                        levels.edit(|s| s.merge_delta(delta));
                    }
                    // A rule given up takes back its `:temp` / `:let`, inside
                    // the binding window the trail uninstalls below.
                    if FRAMES && scopes.any_temporized {
                        let alive = fm.as_ref().map_or(0, |m| m.frames_len);
                        self.rx_temporized_abandon(&mut scopes, alive);
                    }
                    while let Some((i, old)) = (reg_trail.len() > mark.reg)
                        .then(|| reg_trail.pop())
                        .flatten()
                    {
                        if i >= super::rx_scope::UNDO_EXIT {
                            self.rx_scope_undo(&mut scopes, i, old);
                        } else {
                            regs[i] = old;
                        }
                    }
                    // Windows and frames opened after this choice point are dead.
                    if FRAMES {
                        regs.truncate(fm.as_ref().map_or(root.nregs, |m| m.regs_len));
                        frames.truncate(fm.as_ref().map_or(0, |m| m.frames_len));
                    }
                    let target_frame = if FRAMES {
                        fm.and_then(|m| m.frame)
                    } else {
                        None
                    };
                    let same_frame = frame == target_frame;
                    // A choice point of another frame: back to that frame. Every
                    // path that switches ends in `continue 'run`.
                    if !same_frame {
                        match target_frame {
                            Some(f) => {
                                let f = &frames[f as usize];
                                cur = Cur::Callee(Arc::clone(&f.program));
                                base = f.base;
                                pkg = f.pkg;
                            }
                            None => {
                                cur = Cur::Root(root);
                                base = 0;
                                pkg = root_pkg;
                            }
                        }
                        frame = target_frame;
                        match enter_proto {
                            Some((atom, entry, ret_pc, cands, idx, stack_base, window, commit, called, args)) => {
                                let (parsed, sub_pkg, owner_pkg, _) = &cands[idx];
                                let site_atom = &cur.get().atoms[atom as usize];
                                let cand_window = match (called.as_deref(), site_atom) {
                                    (Some(called), _) | (None, RegexAtom::Named(called)) => {
                                        cand_window!(called, cands, idx, entry)
                                    }
                                    _ => None,
                                };
                                let Some(callee) = candidate_program_for(parsed, chars) else {
                                    debug_assert!(false, "a proto's candidates compile");
                                    break 'run None;
                                };
                                enter_frame!(
                                    callee,
                                    (*sub_pkg, Some(*owner_pkg)),
                                    atom,
                                    entry,
                                    ret_pc,
                                    commit,
                                    stack_base,
                                    Some((Arc::clone(&cands), idx)),
                                    window,
                                    cand_window,
                                    false,
                                    called
                                );
                                keep_call_args!(args.as_deref().unwrap_or_default().to_vec());
                            }
                            None => {
                                pc = to_pc;
                                pos = to_pos;
                            }
                        }
                        continue 'run;
                    }
                    match enter_proto {
                        Some((atom, entry, ret_pc, cands, idx, stack_base, window, commit, called, args)) => {
                            let (parsed, sub_pkg, owner_pkg, _) = &cands[idx];
                            let site_atom = &cur.get().atoms[atom as usize];
                            let cand_window = match (called.as_deref(), site_atom) {
                                (Some(called), _) | (None, RegexAtom::Named(called)) => {
                                    cand_window!(called, cands, idx, entry)
                                }
                                _ => None,
                            };
                            let Some(callee) = candidate_program_for(parsed, chars) else {
                                debug_assert!(false, "a proto's candidates compile");
                                break 'run None;
                            };
                            enter_frame!(
                                callee,
                                (*sub_pkg, Some(*owner_pkg)),
                                atom,
                                entry,
                                ret_pc,
                                commit,
                                stack_base,
                                Some((Arc::clone(&cands), idx)),
                                window,
                                cand_window,
                                false,
                                called
                            );
                            keep_call_args!(args.as_deref().unwrap_or_default().to_vec());
                            continue 'run;
                        }
                        None => {
                            pc = to_pc;
                            pos = to_pos;
                        }
                    }
                }
            }
        };
        if FRAMES {
            // Drop the frames the leftover choice points hold.
            stack.clear();
            fmarks.clear();
            frames.clear();
        }
        self.rx_scopes_unwind(&mut scopes);
        self.regex_state.restore_rx_start_rule(root_rule);
        result
    }
}

