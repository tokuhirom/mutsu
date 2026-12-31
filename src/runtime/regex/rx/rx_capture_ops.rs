//! The compiled engine's capture-writing ops. Each one applies the walk's own
//! capture transform (ADR-0135 D4) to the innermost capture level, through
//! `Levels::edit` so a backtrack undoes it.

use super::super::regex_helpers::{
    count_capture_groups, merge_goal_captures, merge_regex_captures,
};
use super::super::regex_match_delta::{
    alternation_tail_delta, capture_group_delta, group_merge_delta,
};
use super::super::regex_match_sep::{separated_capture_delta_syms, separator_stride};
use super::rx_levels::Levels;
use super::{RxOp, RxProgram};
use crate::runtime::Interpreter;
use crate::runtime::regex_types::{RegexAtom, RegexCaptures, RegexPattern};
use crate::symbol::Symbol;

/// Is `pattern` nothing but the call of a rule with arguments, as the body of
/// `<?name(ARGS)>` is?
// Cost: O(1).
fn calls_with_arguments(pattern: &RegexPattern) -> bool {
    matches!(
        pattern.tokens.as_slice(),
        [token] if matches!(&token.atom, RegexAtom::Named(name) if !name.spec().arg_exprs.is_empty())
    )
}

impl Interpreter {
    /// Run one capture op at `pos`: the new position, or `None` on failure.
    /// Only `CapAtom` can move the cursor; it, `Look`, `GoalFail`,
    /// `EmptyRange` and `BareTilde` can fail.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn rx_capture_op(
        &mut self,
        program: &RxProgram,
        op: RxOp,
        regs: &[usize],
        levels: &mut Levels,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
        rule_pkg: Option<Symbol>,
    ) -> Option<usize> {
        match op {
            // Cost: O(1).
            RxOp::OpenCapture => levels.open(pos, true),
            // Cost: O(c), c = the captures the enclosing level sees (one
            // flattened copy).
            RxOp::OpenInline => levels.open_inline(None, None),
            // Cost: O(n + c), n = the names under the token, c = the captures
            // the enclosing level sees plus those of the iterations collected
            // so far (one fold, one flattened copy), as the walk pays per atom.
            RxOp::OpenSepIter {
                tok,
                base,
                sep,
                names,
            } => {
                let token = &program.toks[tok as usize];
                let entries = levels.collected_since(regs[base as usize]).to_vec();
                let folded =
                    rx_sep_fold(token, &program.name_sets[names as usize], entries, false);
                let atom_stride = count_capture_groups(token);
                let fold = if sep {
                    let sep = &token.separator.as_ref().expect("a separated token").pattern;
                    (atom_stride, separator_stride(sep))
                } else {
                    (0, atom_stride)
                };
                levels.open_inline(Some(folded), Some(fold));
            }
            // Cost: O(c), c = the captures the enclosing level sees (one fold,
            // one flattened copy), as the walk pays per iteration.
            RxOp::OpenPlainIter { tok, pos_base } => {
                let stride = count_capture_groups(&program.toks[tok as usize]);
                levels.open_plain_iter(regs[pos_base as usize], stride);
            }
            // Cost: O(c), c = the iteration's captures (one snapshot).
            RxOp::ClosePlainIter => {
                let inner = levels.close();
                levels.edit(|s| s.merge_delta(group_merge_delta(inner)));
            }
            // Cost: O(1).
            RxOp::OpenIsolated => levels.open(pos, false),
            // Cost: O(1).
            RxOp::DropCapture => levels.discard(),
            // Cost: O(c) amortized, c = the closed level's captures (one
            // snapshot); O(1) for a group whose body captures nothing.
            RxOp::CloseCapture { start, nested } => {
                let from = regs[start as usize];
                if nested {
                    let inner = levels.close();
                    levels.edit(|s| s.merge_delta(capture_group_delta(from, pos, inner)));
                } else {
                    // A body that captured nothing is a leaf sub-Match: the slot
                    // `capture_group_delta` builds over an empty level, pushed
                    // without the delta around it.
                    levels.edit(|s| {
                        s.push_positional(crate::runtime::PosSlot {
                            from,
                            to: pos,
                            subcap: None,
                            ..Default::default()
                        })
                    });
                }
            }
            // Cost: `regex_leaf_atom`'s (O(n) for a backreference, n = the
            // characters it compares; O(1) for a marker), plus O(p) for a
            // named-rule interpolation's package stamp, p = package length.
            RxOp::CapAtom(i) => {
                let atom = &program.atoms[i as usize];
                let caps = levels.top().caps();
                let ic = program.atom_ic[i as usize];
                let code_pkg = rule_pkg.filter(|rule| {
                    matches!(atom, RegexAtom::ClosureInterpolation { .. })
                        || (*rule != pkg
                            && matches!(
                                atom,
                                RegexAtom::VarInterp(_)
                                    | RegexAtom::VarInterpMarkless(_)
                                    | RegexAtom::VarAssertion(_)
                            ))
                });
                let (next, delta) = self.with_regex_rule_package_context(code_pkg, |interp| {
                    interp.regex_leaf_atom(atom, chars, pos, caps, pkg, ic)
                })?;
                levels.edit(|s| s.merge_delta(delta));
                return Some(next);
            }
            // Cost: one run of the body for a lookahead; for a lookbehind,
            // one per candidate start (at most the body's longest match
            // back), until one ends at `pos`.
            RxOp::Look(i) => {
                let RegexAtom::Lookaround {
                    pattern,
                    negated,
                    is_behind,
                } = &program.atoms[i as usize]
                else {
                    debug_assert!(false, "a Look op names a lookaround");
                    return None;
                };
                // A markless program's look-around body is markless too: it
                // compares bases over the same subject, so its positions need
                // no mapping (`compile_markless` checked that it compiles).
                let body = if program.markless {
                    super::rx_entry::markless_program_for(pattern)
                } else {
                    super::rx_entry::program_for(pattern)
                };
                let Some(body) = body else {
                    debug_assert!(false, "a compiled lookaround's body compiles");
                    return None;
                };
                let mut vars = levels.top().lexicals();
                // The arguments of `<?name(ARGS)>` belong to the regex around
                // it and see its captures (#25914).
                let around = calls_with_arguments(pattern)
                    .then(|| super::rx_levels::inline_level_caps(levels.top().caps(), None, None));
                // The body is a cursor of its own (rakudo): its `$/` starts
                // where it does and holds none of the enclosing captures, but
                // its code reads and writes the enclosing `:my` lexicals.
                let mut run = |interp: &mut Interpreter, from: usize, end: Option<usize>| {
                    // A straight body (literals and classes, the usual
                    // look-around) has one possible end and no code to write
                    // a lexical with: its atoms answer it without a nested
                    // run. With enclosing `:my` lexicals the run keeps
                    // handing them back, so it is taken as before.
                    if body.straight && vars.is_none() {
                        let found = interp.rx_straight_end(body, chars, from, pkg);
                        let Some(found) = found else { return false };
                        return end.is_none_or(|end| end == found);
                    }
                    let mut seed = around.clone().unwrap_or_default();
                    seed.match_from = from;
                    seed.set_regex_vars_shared(vars.clone());
                    // Found or not, negated or not, the writes its code made
                    // to those lexicals are real.
                    let ran = interp.rx_run_seeded(body, chars, from, pkg, end, Some(seed));
                    let found = ran.is_ok();
                    vars = match ran {
                        Ok((_, caps)) => caps.regex_vars_shared().cloned(),
                        Err(left) => left,
                    };
                    found
                };
                let found = if *is_behind {
                    // A start earlier than `pos` minus the most the body can
                    // consume cannot end at `pos` (#7576), rule calls included
                    // (#12917).
                    // A markless body consumes whole graphemes, so it starts
                    // only on a grapheme boundary.
                    let floor = self.lookbehind_start_floor_in(pattern, chars, pos, pkg);
                    // Matched as rakudo does, reversed, where the pattern
                    // flips; it runs no code, so it writes no lexicals.
                    match self.lookbehind_flipped(pattern, chars, pos, floor, program.markless, pkg) {
                        Some(found) => found,
                        None => (floor..=pos)
                        .filter(|&from| {
                            !program.markless
                                || super::super::regex_helpers::is_grapheme_boundary(chars, from)
                        })
                        .any(|from| run(self, from, Some(pos))),
                    }
                } else {
                    run(self, pos, None)
                };
                levels.set_lexicals(vars);
                if found == *negated {
                    return None;
                }
            }
            // Cost: O(1) amortized to merge the delta, plus `regex_code_atom`'s
            // own cost (one run of the user's code).
            RxOp::Code(i) => {
                let (next, delta) = self.regex_code_atom(
                    &program.atoms[i as usize],
                    chars,
                    pos,
                    levels.top().caps(),
                    pkg,
                    rule_pkg,
                )?;
                levels.edit(|s| s.merge_delta(delta));
                return Some(next);
            }
            // Cost: O(v) amortized to merge the delta, v = the lexicals the
            // declaration introduces, plus `regex_var_decl_atom`'s own cost
            // (one run of each initializer).
            RxOp::VarDecl(i) => {
                let RegexAtom::VarDecl { code } = &program.atoms[i as usize] else {
                    debug_assert!(false, "a VarDecl op names a declaration atom");
                    return None;
                };
                let (next, delta) =
                    self.in_rule_package(rule_pkg, pkg, |interp| {
                        interp.regex_var_decl_atom(code, chars, pos, levels.top().caps(), pkg)
                    })?;
                levels.edit(|s| s.merge_delta(delta));
                return Some(next);
            }
            // Cost: O(1) amortized for the aliases the compiler accepts.
            RxOp::Named {
                tok,
                start,
                pos_base,
            } => levels.edit(|s| {
                crate::runtime::regex::regex_match_core::store_apply_named_capture(
                    s,
                    &program.toks[tok as usize],
                    regs[start as usize],
                    pos,
                    regs[pos_base as usize],
                )
            }),
            // Cost: O(a + n·m), a = the atom's capture groups, n = the names
            // under it (the walk's zero arm, same order), m = the names the
            // level has filed.
            RxOp::ZeroArm {
                tok,
                pos_base,
                plan,
            } => {
                let token = &program.toks[tok as usize];
                let plan = &program.zero_arms[plan as usize];
                levels.edit(|s| {
                    s.reserve_nil(&plan.flags);
                    if plan.named_zero_capture {
                        crate::runtime::regex::regex_match_core::store_apply_named_capture(
                            s,
                            token,
                            pos,
                            pos,
                            regs[pos_base as usize],
                        );
                    }
                    for &n in plan.list_names.iter() {
                        s.insert_named_quantified_sym(n);
                    }
                });
            }
            // Cost: O(n·m), n = the names under the token, m = the names the
            // level has filed.
            RxOp::QuantNames { names } => {
                levels.edit(|s| {
                    for &n in program.name_sets[names as usize].iter() {
                        s.insert_named_quantified_sym(n);
                    }
                });
            }
            // Cost: O(t + (k + n)·m), t = the capture-trail entries since the
            // quantifier began, k = those that filed a name, n = the names
            // under the token, m = the names the level has filed.
            RxOp::SepNames { base, names } => {
                let since = regs[base as usize];
                levels.edit(|s| s.mark_filed_quantified(since, &program.name_sets[names as usize]));
            }
            // Cost: O(k), k = the slots folded.
            RxOp::Fold { tok, pos_base } => {
                let stride =
                    super::super::regex_helpers::count_capture_groups(&program.toks[tok as usize]);
                levels.edit(|s| s.fold_quantified(regs[pos_base as usize], stride, true));
            }
            // Cost: O(p + n), p = the alternation's slots, n = its
            // list-valued names; O(1) when it has neither.
            RxOp::AltTail {
                alt,
                pos_base,
                suppress_padding,
            } => {
                let pos_base = regs[pos_base as usize];
                let taken = levels.top().caps().positional.len() - pos_base;
                let flags = &program.alts[alt as usize].positional;
                // An enclosing quantifier folds the slots into lists itself.
                if !suppress_padding && levels.top().has_unlisted_slot(pos_base, flags) {
                    levels.edit(|s| s.list_slots(pos_base, flags));
                }
                if let Some(delta) =
                    alternation_tail_delta(&program.alts[alt as usize], taken, suppress_padding)
                {
                    levels.edit(|s| s.merge_delta(delta));
                }
            }
            // Cost: O(c) for the first branch's captures, plus one nested
            // run per other branch; when `seeded`, also O(v) per other branch,
            // v = the captures visible to it (its seed).
            RxOp::ConjTail { tok, start, seeded } => {
                let RegexAtom::Conjunction(branches) = &program.toks[tok as usize].atom else {
                    unreachable!("a ConjTail names a conjunction token");
                };
                let from = regs[start as usize];
                let mut merged = merge_regex_captures(RegexCaptures::default(), levels.close());
                for branch in &branches[1..] {
                    // A markless program's branches are markless too
                    // (`compile_markless` checked that they compile).
                    let branch_program = if program.markless {
                        super::rx_entry::markless_program_for(branch)
                    } else {
                        super::rx_entry::program_for(branch)
                    }
                    .expect("a compiled conjunction's branches compile");
                    // Every other branch is part of the same regex too: its
                    // nested run starts from the enclosing level's view and the
                    // earlier branches' captures, as rakudo's one cursor has them.
                    let seed = seeded.then(|| {
                        super::rx_levels::inline_level_caps(
                            levels.top().caps(),
                            Some(merged.clone()),
                            None,
                        )
                    });
                    let ran =
                        self.rx_run_seeded(branch_program, chars, from, pkg, Some(pos), seed);
                    let mut caps = match ran {
                        Ok((_, caps)) => caps,
                        Err(left) => {
                            if seeded {
                                levels.set_lexicals(left);
                            }
                            return None;
                        }
                    };
                    if seeded {
                        levels.set_lexicals(caps.regex_vars_shared().cloned());
                    }
                    caps.set_outer_backref(None);
                    merged = merge_regex_captures(merged, caps);
                }
                levels.edit(|s| s.merge_delta(merged));
            }
            // Cost: O(1).
            RxOp::Collect { sep } => levels.collect(sep),
            // Cost: O(c), c = the captures of the inner pattern and the goal
            // (one close, one merge).
            RxOp::GoalEnd { base } => {
                let goal_caps = levels.close();
                let inner_caps = levels
                    .drain_collected(regs[base as usize])
                    .pop()
                    .map(|(_, caps)| caps)
                    .unwrap_or_default();
                // As the walk's `GoalMatch` arm merges them.
                let merged = merge_goal_captures(goal_caps, inner_caps);
                levels.edit(|s| s.merge_delta(merged));
            }
            // Cost: O(1).
            // Cost: O(k), k = the characters of the key and value it files.
            RxOp::HashCap {
                tok,
                start,
                pos_base,
            } => {
                let token = &program.toks[tok as usize];
                let (from, base) = (regs[start as usize], regs[pos_base as usize]);
                levels.edit(|s| {
                    super::super::regex_match_delta::apply_hash_capture(
                        s, chars, token, from, pos, base,
                    )
                });
            }
            // Cost: O(1).
            RxOp::BareTilde => {
                let err = crate::value::RuntimeError::new(
                    "Unrecognized regex metacharacter ~ (must be quoted to match literally)",
                );
                crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|e| {
                    e.borrow_mut().get_or_insert(err);
                });
                return None;
            }
            // Cost: O(1).
            RxOp::EmptyRange => {
                crate::runtime::regex::regex_eval::set_quantifier_value_error("empty-range", "Quantifier range is empty");
                return None;
            }
            RxOp::GoalFail { tok } => {
                let RegexAtom::GoalMatch { goal_text, .. } = &program.toks[tok as usize].atom
                else {
                    debug_assert!(false, "a GoalFail names a goal-match token");
                    return None;
                };
                crate::runtime::regex::regex_resolve::record_goal_failure(goal_text, pos);
                return None;
            }
            // Cost: O(n + c), n = the names under the token, c = the
            // captures across the collected iterations.
            RxOp::SepEmit { tok, base, names } => {
                let token = &program.toks[tok as usize];
                let entries = levels.drain_collected(regs[base as usize]);
                let delta =
                    rx_sep_fold(token, &program.name_sets[names as usize], entries, true);
                levels.edit(|s| s.merge_delta(delta));
            }
            _ => unreachable!("not a capture op: {op:?}"),
        }
        Some(pos)
    }
}


/// The capture delta of the separated quantifier `token`'s collected
/// iterations, `(is_separator, captures)` in match order, folded side by
/// side as the walk's chain does (`separated_capture_delta`). With
/// `trailing`, a last separator is a `%%` chain's trailing one.
// Cost: O(n + c), n = the names under the token (`names`, interned when
// the pattern compiled), c = the iterations' captures.
fn rx_sep_fold(
    token: &crate::runtime::regex_types::RegexToken,
    names: &[Symbol],
    mut entries: Vec<(bool, RegexCaptures)>,
    at_end: bool,
) -> RegexCaptures {
    let names = names.iter().copied();
    let trailing = (at_end && entries.last().is_some_and(|(sep, _)| *sep))
        .then(|| entries.pop().map(|(_, caps)| caps))
        .flatten();
    let (seps, atoms): (Vec<_>, Vec<_>) = entries.into_iter().partition(|(s, _)| *s);
    let atoms: Vec<RegexCaptures> = atoms.into_iter().map(|(_, c)| c).collect();
    let seps: Vec<RegexCaptures> = seps.into_iter().map(|(_, c)| c).collect();
    // Zero iterations fold an empty chain: the names marked, and the
    // atom's and separator's positional slots reserved as empty lists.
    let sep = &token.separator.as_ref().expect("a separated token").pattern;
    separated_capture_delta_syms(
        names,
        &atoms,
        &seps,
        trailing.as_ref(),
        count_capture_groups(token),
        separator_stride(sep),
    )
}

/// Does `pattern` hold a `<(` / `)>` marker at its own capture level -- not
/// inside a nested capture group (which scopes its own markers) or a
/// lookaround (a nested run)? A capture group whose body does is its own
/// Match, so the markers must land on the group's level (#11570).
// Cost: O(n), n = atoms of `pattern` at its own level.
pub(super) fn pattern_sets_capture_marker(pattern: &RegexPattern) -> bool {
    pattern.tokens.iter().any(|t| {
        t.separator
            .as_ref()
            .is_some_and(|sep| pattern_sets_capture_marker(&sep.pattern))
            || match &t.atom {
                RegexAtom::CaptureStartMarker | RegexAtom::CaptureEndMarker => true,
                RegexAtom::Group(p) => pattern_sets_capture_marker(p),
                RegexAtom::Alternation(alts)
                | RegexAtom::SequentialAlternation(alts)
                | RegexAtom::Conjunction(alts) => alts.iter().any(pattern_sets_capture_marker),
                _ => false,
            }
    })
}
