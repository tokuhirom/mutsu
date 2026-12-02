//! The compound constructs of the regex compiler (`rx_compile`): ordered
//! alternation (`||`) and separated quantifiers (`%` / `%%`). Split out to
//! keep `rx_compile.rs` within the file-size budget; the layout rules are the
//! ones `rx_compile`'s module doc states.

use super::super::regex_helpers::{
    alternation_list_flags, atom_contains_backref, atom_contains_code,
};
use super::RxOp;
use super::rx_compile::{
    Compiler, Decline, atom_captures, pattern_captures, pattern_contains_backref,
    pattern_contains_code, pattern_reads_enclosing_state,
};
use crate::runtime::regex_types::{RegexAtom, RegexPattern, RegexQuant, RegexToken};

/// Do the captures matching `atom` takes at its own level consist of named
/// captures only? Then a separated quantifier's iterations need no capture
/// level of their own: nothing positional is numbered per iteration, and no
/// `<(` / `)>` marker or nested-run merge reaches the level.
fn atom_files_names_only(atom: &RegexAtom) -> bool {
    match atom {
        RegexAtom::CaptureGroup(_)
        | RegexAtom::CaptureStartMarker
        | RegexAtom::CaptureEndMarker
        | RegexAtom::Lookaround { .. }
        | RegexAtom::Conjunction(_)
        | RegexAtom::GoalMatch { .. } => false,
        RegexAtom::Group(p) => pattern_files_names_only(p),
        RegexAtom::Alternation(alts) | RegexAtom::SequentialAlternation(alts) => {
            alts.iter().all(pattern_files_names_only)
        }
        _ => true,
    }
}

fn pattern_files_names_only(pattern: &RegexPattern) -> bool {
    pattern.tokens.iter().all(|t| {
        !t.subrule_call_capture
            && atom_files_names_only(&t.atom)
            && t.separator
                .as_ref()
                .is_none_or(|sep| pattern_files_names_only(&sep.pattern))
    })
}

impl Compiler {
    /// `a || b || c`, as `walk_seq_alternation` drives it: every way branch
    /// *k* can match is tried against the rest of the pattern before branch
    /// *k+1* is entered. Each branch ends with an `AltTail` that pads the
    /// alternation's positional slot space and marks its list-valued names
    /// (`alternation_branch_delta`). Under ratchet the alternation commits to
    /// the first branch that matches and to that branch's first end,
    /// zero-width or not.
    pub(super) fn seq_alternation(
        &mut self,
        token: &RegexToken,
        alts: &[RegexPattern],
    ) -> Result<(), Decline> {
        let alt = self.alts.len() as u32;
        self.alts.push(alternation_list_flags(alts));
        let pos_base = self.reg();
        self.ops.push(RxOp::PosBase(pos_base));
        let height = token.ratchet.then(|| self.reg());
        if let Some(h) = height {
            self.ops.push(RxOp::Height(h));
        }
        let suppress_padding = self.quant_alt_depth > 0;
        let mut joins = Vec::with_capacity(alts.len());
        for (k, branch) in alts.iter().enumerate() {
            let split = (k + 1 < alts.len()).then(|| {
                self.ops.push(RxOp::Split { prefer: 0, alt: 0 }); // patched below
                self.pc() - 1
            });
            self.pattern(branch)?;
            self.ops.push(RxOp::AltTail {
                alt,
                pos_base,
                suppress_padding,
            });
            if let Some(h) = height {
                self.ops.push(RxOp::Cut(h));
            }
            if let Some(split) = split {
                joins.push(self.pc());
                self.ops.push(RxOp::Jmp(0)); // patched below
                let next = self.pc();
                self.ops[split as usize] = RxOp::Split {
                    prefer: split + 1,
                    alt: next,
                };
            }
        }
        let end = self.pc();
        for j in joins {
            self.ops[j as usize] = RxOp::Jmp(end);
        }
        Ok(())
    }

    /// `a | b | c`, as `drive_alternation_candidates` drives it: one
    /// `LtmAlt` ranks the branches at run time and enters them best first,
    /// each one only after every higher-ranked branch has failed against the
    /// rest of the pattern. Branch captures merge as for `||` (`AltTail`).
    /// Under ratchet the alternation commits to the first branch that
    /// matches, and to that branch's first end.
    pub(super) fn ltm_alternation(
        &mut self,
        token: &RegexToken,
        alts: &[RegexPattern],
    ) -> Result<(), Decline> {
        let alt = self.alts.len() as u32;
        self.alts.push(alternation_list_flags(alts));
        let pos_base = self.reg();
        self.ops.push(RxOp::PosBase(pos_base));
        let height = token.ratchet.then(|| self.reg());
        if let Some(h) = height {
            self.ops.push(RxOp::Height(h));
        }
        // Reserved before the branches, which may hold `|`s of their own.
        let table = self.ltm_alts.len();
        let tok = self.toks.len() as u32;
        self.toks.push(token.clone());
        self.ltm_alts.push(super::LtmAltTable {
            tok,
            pcs: Box::default(),
            nfa: Default::default(),
            exact: self.exact,
        });
        self.ops.push(RxOp::LtmAlt(table as u32));
        let suppress_padding = self.quant_alt_depth > 0;
        let mut pcs = Vec::with_capacity(alts.len());
        let mut joins = Vec::with_capacity(alts.len());
        for branch in alts {
            pcs.push(self.pc());
            self.pattern(branch)?;
            self.ops.push(RxOp::AltTail {
                alt,
                pos_base,
                suppress_padding,
            });
            if let Some(h) = height {
                self.ops.push(RxOp::Cut(h));
            }
            joins.push(self.pc());
            self.ops.push(RxOp::Jmp(0)); // patched below
        }
        let end = self.pc();
        for j in joins {
            self.ops[j as usize] = RxOp::Jmp(end);
        }
        self.ltm_alts[table].pcs = pcs.into_boxed_slice();
        Ok(())
    }

    /// `inner ~ goal`, as the walk's `GoalMatch` arm matches it: every end of
    /// the inner pattern (a regex of its own, so a level of its own) is a start
    /// for the goal (another), whose every end is a candidate; both levels'
    /// captures merge with the goal's first. A goal that matches nowhere after
    /// an end of the inner pattern records the failure for the "expected goal"
    /// report. Under ratchet the atom commits to its first end.
    pub(super) fn goal_match(
        &mut self,
        token: &RegexToken,
        goal: &RegexPattern,
        inner: &RegexPattern,
    ) -> Result<(), Decline> {
        // Both sides are part of the enclosing regex: code, a `$x` lexical
        // and a backreference in one see the enclosing level's captures (the
        // walk's outer-captures seed; rakudo's one cursor). A side matched in
        // place sees them as they are; a side with a level of its own gets an
        // inline one, which carries that view.
        let shares_scope = [goal, inner]
            .iter()
            .any(|p| pattern_contains_backref(p) || pattern_reads_enclosing_state(p));
        let open_side = if shares_scope {
            RxOp::OpenInline
        } else {
            RxOp::OpenIsolated
        };
        // `GoalEnd` merges the two sides with the goal's positional slots
        // first and every name in match order (`merge_goal_captures`). When
        // the goal files only names (`'[' ~ ']' <list>`, the grammar case,
        // whose goal at most calls `<.ws>`), that merge is what matching both
        // sides in place produces, so neither gets a level of its own
        // (ADR-10488 D3).
        let in_place = pattern_files_names_only(goal);
        let height = token.ratchet.then(|| self.reg());
        if let Some(h) = height {
            self.ops.push(RxOp::Height(h));
        }
        let base = (!in_place).then(|| self.reg());
        if let Some(base) = base {
            self.ops.push(RxOp::SepBase(base));
            self.ops.push(open_side);
        }
        let prior_goal_inner_source_order = self.goal_inner_source_order;
        self.goal_inner_source_order |= token.ratchet;
        let inner_result = self.pattern(inner);
        self.goal_inner_source_order = prior_goal_inner_source_order;
        inner_result?;
        // A frugal tail (`'(' ~ ')' .*?`) keeps growing under ratchet until
        // the goal matches, so its choice points must stay live for the goal.
        let frugal_tail = inner.tokens.last().is_some_and(|t| t.frugal);
        if let Some(h) = height
            && !frugal_tail
        {
            // A token's `~` commits the inner pattern before testing its goal:
            // the goal may not make a later LTM branch win retroactively.
            // Rules leave these choices live so a failed goal can backtrack
            // into the inner pattern, as `rule-goal-inner-alternation-backtrack`
            // pins.
            self.ops.push(RxOp::Cut(h));
        }
        if base.is_some() {
            self.ops.push(RxOp::Collect { sep: false });
        }
        // The failure handler sits below the goal's own choice points, so it is
        // reached only when the goal found nothing after this inner end.
        let handler_height = self.reg();
        self.ops.push(RxOp::Height(handler_height));
        let split = self.pc();
        self.ops.push(RxOp::Split { prefer: 0, alt: 0 }); // patched below
        if base.is_some() {
            self.ops.push(open_side);
        }
        self.pattern(goal)?;
        if let Some(base) = base {
            self.ops.push(RxOp::GoalEnd { base });
        }
        self.ops.push(RxOp::GoalOk {
            height: handler_height,
        });
        let join = self.pc();
        self.ops.push(RxOp::Jmp(0)); // patched below
        let handler = self.pc();
        let tok = self.toks.len() as u32;
        self.toks.push(token.clone());
        self.ops.push(RxOp::GoalFail { tok });
        let end = self.pc();
        self.ops[join as usize] = RxOp::Jmp(end);
        self.ops[split as usize] = RxOp::Split {
            prefer: split + 1,
            alt: handler,
        };
        if let Some(h) = height {
            self.ops.push(RxOp::Cut(h));
        }
        Ok(())
    }

    /// `a & b & c`, as `drive_conjunction_candidates` drives it: every end
    /// of the first branch, in priority order, is a candidate once each
    /// other branch matches exactly the same span. The first branch runs
    /// inline in a capture level of its own; the others are checked by
    /// `ConjTail` with a nested run of their own programs, so each must
    /// compile (`conjunction-branch`). Under ratchet the conjunction commits
    /// to the first end that every branch agrees on.
    pub(super) fn conjunction(
        &mut self,
        token: &RegexToken,
        branches: &[RegexPattern],
    ) -> Result<(), Decline> {
        let Some((first, rest)) = branches.split_first() else {
            // An empty conjunction matches zero-width.
            return Ok(());
        };
        if rest
            .iter()
            .any(|b| super::rx_entry::program_for(b).is_none())
        {
            return Err("conjunction-branch");
        }
        // Every branch shares the enclosing regex's scope, so code, a `$x`
        // lexical and a backreference in one see the enclosing level's
        // captures and match start (the walk's outer-captures seed): the first
        // branch's level is an inline one, and the others' nested runs are
        // seeded with the same view.
        let shares_scope =
            |p: &RegexPattern| pattern_reads_enclosing_state(p) || pattern_contains_backref(p);
        let seeded = rest.iter().any(shares_scope);
        let start = self.reg();
        self.ops.push(RxOp::Mark(start));
        let height = token.ratchet.then(|| self.reg());
        if let Some(h) = height {
            self.ops.push(RxOp::Height(h));
        }
        self.ops.push(if shares_scope(first) {
            RxOp::OpenInline
        } else {
            RxOp::OpenCapture
        });
        self.pattern(first)?;
        let tok = self.toks.len() as u32;
        self.toks.push(token.clone());
        self.ops.push(RxOp::ConjTail { tok, start, seeded });
        if let Some(h) = height {
            self.ops.push(RxOp::Cut(h));
        }
        Ok(())
    }

    /// `atom ** min..max % sep` (and `%%`, which may end on a separator), as
    /// the walk's separated quantifier matches it. The first atom is not
    /// required to advance; every later separator-and-atom step is. Without
    /// ratchet every longer chain is tried
    /// before a shorter one unless frugal, a chain's `%%` trailing separator
    /// before its plain end, and zero iterations first when frugal. Under ratchet
    /// each atom and separator takes
    /// its first match, the chain grows while it can, and nothing is given
    /// back. Captures fold side by side (`SepEmit`).
    pub(super) fn separated(
        &mut self,
        token: &RegexToken,
        sep: &RegexPattern,
        trailing: bool,
    ) -> Result<(), Decline> {
        // Each atom and separator then matches in a capture level of its own,
        // collected for `SepEmit` to fold side by side. When the only captures
        // are names (`<pair>+ % ','`, the grammar case, including a `rule`'s
        // `<.ws>` on either side), there is nothing to fold side by side: the
        // fold lists names in match order (#10574), which is what filing in
        // place gives, so the iterations file straight into this level and
        // `SepNames` marks what they filed quantified (ADR-10488 D3). Code in
        // an iteration reads the iterations folded so far (below), which
        // filing in place does not present, so it keeps the levels.
        // A name on the token itself (`<alpha>+ % ','`, `<x=foo>+ % ','`)
        // is applied to each atom's span, as the walk's chain applies it per
        // iteration: one more name filed in place.
        let named = token.named_capture.is_some();
        let captures = named || atom_captures(&token.atom) || pattern_captures(sep);
        let code = atom_contains_code(&token.atom) || pattern_contains_code(sep);
        let direct = captures
            && !code
            && atom_files_names_only(&token.atom)
            && pattern_files_names_only(sep);
        let collect = captures && !direct;
        // Code in an atom or separator reads the captures too: `$/[*-1][*-1]`
        // addresses the iterations folded so far with this one's folded in
        // place (Net::Whois's octet check).
        // Without captures to collect there is no level, and the code reads
        // the enclosing one.
        // A backreference reads the iterations folded so far too: a level of
        // its own must not hide them.
        let atom_view =
            collect && (atom_contains_code(&token.atom) || atom_contains_backref(&token.atom));
        let sep_view = collect && (pattern_contains_code(sep) || pattern_contains_backref(sep));
        let (min, max) = match token.quant {
            RegexQuant::ZeroOrMore => (0, None),
            RegexQuant::OneOrMore => (1, None),
            RegexQuant::Repeat(min, max) => (min, max),
            // Read at run time; see `dyn_bounds` below.
            RegexQuant::RepeatCode(_) => (0, None),
            RegexQuant::One | RegexQuant::ZeroOrOne => return Err("separator-quant"),
        };
        if max.is_some_and(|max| min > max) {
            // Raised where the cursor reaches it, as for an unseparated one.
            self.ops.push(RxOp::EmptyRange);
            return Ok(());
        }
        // `** 0 % sep`: only the zero-iteration arm, whose captures (empty
        // lists, an alias over the empty span) the loop's exit files.
        let no_iteration = max == Some(0);
        let Some((min, max)) = self.counted_bounds(min, max) else {
            return Ok(());
        };
        // `atom ** { code } % sep`: the count is evaluated where the
        // quantifier is reached, as `x ** { code }` does (`repeat_code`), and
        // the bounds are checked against registers: the loop head as
        // `RepeatDyn` over a zero minimum, the first atom (outside the loop)
        // against the maximum, and the count at the exits against the minimum.
        let dyn_bounds = matches!(token.quant, RegexQuant::RepeatCode(_)).then(|| {
            let (lo, hi, zero) = (self.reg(), self.reg(), self.reg());
            let tok = self.toks.len() as u32;
            self.toks.push(token.clone());
            self.ops.push(RxOp::RepeatCount {
                tok,
                min: lo,
                max: hi,
            });
            self.ops.push(RxOp::CtrZero(zero));
            self.has_code = true;
            (lo, hi, zero)
        });
        let ratchet = token.ratchet;
        // Under ratchet a frugal chain still grows on demand, as raku's does;
        // the walk's ratcheted scan grew it eagerly and offered each length,
        // running code in an atom or separator once per length scanned.
        let base = collect.then(|| self.reg());
        if let Some(b) = base {
            self.ops.push(RxOp::SepBase(b));
        }
        let filed_from = direct.then(|| self.reg());
        if let Some(b) = filed_from {
            self.ops.push(RxOp::CapMark(b));
        }
        let alias = named.then(|| {
            let (pos_base, start) = (self.reg(), self.reg());
            self.ops.push(RxOp::PosBase(pos_base));
            (pos_base, start)
        });
        let ctr = self.reg();
        self.ops.push(RxOp::CtrZero(ctr));
        // Greedy ratchet is possessive; a frugal chain stays open to growth.
        let whole = (ratchet && !token.frugal).then(|| self.reg());
        if let Some(h) = whole {
            self.ops.push(RxOp::Height(h));
        }
        // Zero iterations: preferred last, and only reachable when the first
        // atom fails outright under ratchet (the cut at `emit` drops it).
        let zero_split = (min == 0 || ratchet || dyn_bounds.is_some()).then(|| {
            self.ops.push(RxOp::Split { prefer: 0, alt: 0 }); // patched below
            self.pc() - 1
        });
        let tok = self.toks.len() as u32;
        self.toks.push(token.clone());
        let names = self.quantified_names(token);
        let open = |view: bool, sep: bool| match base {
            Some(base) if view => Some(RxOp::OpenSepIter {
                tok,
                base,
                sep,
                names,
            }),
            _ => None,
        };
        let (atom_open, sep_open) = (open(atom_view, false), open(sep_view, true));
        if no_iteration {
            // The counter is 0 here: the first iteration is never entered.
            self.ops.push(RxOp::AtLeast { ctr, min: 1 });
        }
        self.collected(collect, atom_open, false, |c| {
            c.committed(ratchet, |c| c.separated_item(token, tok, alias))
        })?;
        self.ops.push(RxOp::CtrInc(ctr));
        if let Some((_, hi, _)) = dyn_bounds {
            self.ops.push(RxOp::AtMostReg { ctr, max: hi });
        }
        let head = self.pc();
        self.ops.push(RxOp::Jmp(0)); // patched below
        let ext = self.pc();
        let step = self.reg();
        self.ops.push(RxOp::Mark(step));
        self.collected(collect, sep_open, true, |c| {
            c.committed(ratchet, |c| c.pattern(sep))
        })?;
        self.collected(collect, atom_open, false, |c| {
            c.committed(ratchet, |c| c.separated_item(token, tok, alias))
        })?;
        self.ops.push(RxOp::Advanced { start: step });
        self.ops.push(RxOp::CtrInc(ctr));
        self.ops.push(RxOp::Jmp(head));
        let emit = self.pc();
        self.ops[head as usize] = match dyn_bounds {
            Some((_, hi, zero)) => RxOp::RepeatDyn {
                ctr,
                min: zero,
                max: hi,
                body: ext,
                exit: emit,
                greedy: !token.frugal,
            },
            None => RxOp::Repeat {
                ctr,
                min: 0,
                max,
                body: ext,
                exit: emit,
                greedy: !token.frugal,
            },
        };
        if let Some(h) = whole {
            self.ops.push(RxOp::Cut(h));
        }
        self.at_least(ctr, min, dyn_bounds);
        let mut to_end = Vec::new();
        if trailing {
            let h = ratchet.then(|| self.reg());
            if let Some(h) = h {
                self.ops.push(RxOp::Height(h));
            }
            let split = self.pc();
            self.ops.push(RxOp::Split { prefer: 0, alt: 0 }); // patched below
            self.collected(collect, sep_open, true, |c| c.pattern(sep))?;
            if let Some(h) = h {
                self.ops.push(RxOp::Cut(h));
            }
            to_end.push((split, true));
        }
        if let Some(split) = zero_split {
            to_end.push((self.pc(), false));
            self.ops.push(RxOp::Jmp(0)); // patched below
            let zero = self.pc();
            self.ops[split as usize] = if token.frugal {
                RxOp::Split {
                    prefer: zero,
                    alt: split + 1,
                }
            } else {
                RxOp::Split {
                    prefer: split + 1,
                    alt: zero,
                }
            };
            if let Some(h) = whole {
                self.ops.push(RxOp::Cut(h));
            }
            self.at_least(ctr, min, dyn_bounds);
        }
        let end = self.pc();
        for (at, is_split) in to_end {
            self.ops[at as usize] = if is_split {
                RxOp::Split {
                    prefer: at + 1,
                    alt: end,
                }
            } else {
                RxOp::Jmp(end)
            };
        }
        if let Some(base) = base {
            self.ops.push(RxOp::SepEmit { tok, base, names });
        }
        if let Some(base) = filed_from {
            self.ops.push(RxOp::SepNames { base, names });
        }
        Ok(())
    }

    /// The minimum-count check at a separated quantifier's exit: static, or
    /// read from the `** { … }` registers.
    fn at_least(&mut self, ctr: u16, min: u32, dyn_bounds: Option<(u16, u16, u16)>) {
        self.ops.push(match dyn_bounds {
            Some((lo, _, _)) => RxOp::AtLeastReg { ctr, min: lo },
            None => RxOp::AtLeast { ctr, min },
        });
    }

    /// One atom of a separated quantifier, with the token's own name applied
    /// over its span when `alias` holds the registers for it.
    fn separated_item(
        &mut self,
        token: &RegexToken,
        tok: u32,
        alias: Option<(u16, u16)>,
    ) -> Result<(), Decline> {
        if let Some((_, start)) = alias {
            self.ops.push(RxOp::Mark(start));
        }
        self.atom(token)?;
        if let Some((pos_base, start)) = alias {
            self.ops.push(RxOp::Named {
                tok,
                start,
                pos_base,
            });
        }
        Ok(())
    }

    /// Emit `body`, in a capture level collected as one separated-quantifier
    /// iteration (a separator's when `sep`) when `collect`: the level `open`
    /// (an iteration's `OpenSepIter`) when given, else a plain `OpenCapture`.
    fn collected(
        &mut self,
        collect: bool,
        open: Option<RxOp>,
        sep: bool,
        body: impl FnOnce(&mut Self) -> Result<(), Decline>,
    ) -> Result<(), Decline> {
        if collect {
            self.ops.push(open.unwrap_or(RxOp::OpenCapture));
        }
        body(self)?;
        if collect {
            self.ops.push(RxOp::Collect { sep });
        }
        Ok(())
    }

    /// Emit `body`, committed to its first match when `ratchet`.
    fn committed(
        &mut self,
        ratchet: bool,
        body: impl FnOnce(&mut Self) -> Result<(), Decline>,
    ) -> Result<(), Decline> {
        let h = ratchet.then(|| self.reg());
        if let Some(h) = h {
            self.ops.push(RxOp::Height(h));
        }
        body(self)?;
        if let Some(h) = h {
            self.ops.push(RxOp::Cut(h));
        }
        Ok(())
    }
}
