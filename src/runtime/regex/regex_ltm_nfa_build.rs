//! Building the declarative-prefix NFA of ADR-0125 from a parsed pattern.
//!
//! The builder works backwards, in continuation-passing style: every
//! `build_*` function is handed the node its sub-graph must continue to and
//! returns the sub-graph's entry node. A quantified atom is compiled once per
//! unrolled copy, so no node is ever shared between two places in the
//! pattern — except a rule's body, which is compiled once per NFA as a
//! procedure ending in [`NfaNode::Return`] and entered by a
//! [`NfaNode::Call`] from every place that calls it.
//!
//! Every atom first goes through `ltm_atom_mode`, the classifier Rakudo's NFA
//! construction is mirrored in, so what is a fate is decided in one place.
//! What is left is either structure (groups, `|`, `||`, quantifiers, subrule
//! calls) or a leaf that the existing single-atom matchers answer at
//! simulation time.
//!
//! The builder never declines: a construct it cannot follow statically is a
//! fate (as in Rakudo's NFA), a call resolved at run time
//! ([`NfaNode::DynCall`]), or a region measured by an NFA of its own
//! ([`NfaNode::Sub`]).

use super::super::*;
use super::regex_helpers::named_lookup_is_ws;
use crate::core_ext::RegexPatternRegexEngineCachesExt;
use super::regex_ltm_litend::{open_after_token, open_at_pattern_start, token_keeps_open};
use super::regex_ltm_nfa::{LeafKind, LtmNfa, NfaNode, NfaRoot, SubKind};
use super::regex_ltm_nfa_deps::{record_body_stable, record_candidates, record_method_overload};
use super::regex_ltm_rank::{LtmAtomMode, ltm_atom_mode};
use super::regex_token_resolve::ParsedTokenCandidate;
use rustc_hash::FxHashMap as HashMap;
use std::sync::Arc;

/// The most copies of an atom a counted quantifier (`** 2..5`, `+ % ','`) is
/// unrolled into. Past it, a minimum ends in a fate after this many copies
/// and a maximum is treated as unbounded.
const MAX_UNROLL: usize = 32;

/// Past this many nodes a counted quantifier is no longer unrolled at all:
/// `** m..n` compiles like `+` (or `*` when `m` is 0). Nested counted
/// quantifiers multiply their copies, and a measurement only needs the
/// furthest end, which the looser loop can only lengthen.
const UNROLL_BUDGET: usize = 1 << 16;

/// How deeply [`NfaNode::Sub`] regions may nest while building. A rule whose
/// `:m` body calls itself would otherwise build its stripped copy forever;
/// past the bound the region is a fate.
const MAX_SUB_DEPTH: usize = 8;

/// What one iteration of a counted quantifier consists of.
#[derive(Clone, Copy)]
enum Unit {
    /// The atom alone: every iteration of an unseparated quantifier, and the
    /// first iteration of a separated one.
    Atom,
    /// Separator, then atom: a separated quantifier's later iterations.
    SepAtom,
}

pub(super) struct NfaBuilder<'a> {
    interp: &'a mut Interpreter,
    nodes: Vec<NfaNode>,
    /// `(rule name, package it is looked up in, inherited :i)` -> the entry
    /// of that rule's procedure.
    procs: HashMap<(Symbol, Symbol, bool), u32>,
    /// The single [`NfaNode::Return`] every procedure ends in.
    ret: u32,
    /// How many [`NfaNode::Sub`] builds enclose this one.
    sub_depth: usize,
}

impl<'a> NfaBuilder<'a> {
    // Cost: O(1).
    pub(super) fn new(interp: &'a mut Interpreter, sub_depth: usize) -> Self {
        NfaBuilder {
            interp,
            nodes: vec![NfaNode::Return],
            procs: HashMap::default(),
            ret: 0,
            sub_depth,
        }
    }

    /// Compile `pattern`, walked in `pkg`, with `inherited_ic` from a `:i`
    /// caller (applied at the pattern's top level only, as
    /// `subrule_candidate_ends` does).
    // Cost: O(s), s = nodes of the result, plus one candidate resolution per
    // distinct rule it can call.
    pub(super) fn build(
        mut self,
        pattern: &RegexPattern,
        pkg: Symbol,
        inherited_ic: bool,
    ) -> LtmNfa {
        let accept = self.push(NfaNode::Accept);
        let start = self.build_pattern(pattern, pkg, inherited_ic, true, accept);
        LtmNfa::new(self.nodes, start, Vec::new(), pkg)
    }

    /// One NFA for all of a proto's `candidates`, the way Rakudo builds one for
    /// the proto (#9643): see [`Self::build_roots`].
    // Cost: as `build_roots`.
    pub(super) fn build_proto(self, candidates: &[ParsedTokenCandidate], root_pkg: Symbol) -> LtmNfa {
        self.build_roots(
            candidates
                .iter()
                .map(|(parsed, sub_pkg, _, _)| (&**parsed, *sub_pkg)),
            root_pkg,
        )
    }

    /// One NFA for all the branches of a `|`, walked in `pkg`: see
    /// [`Self::build_roots`].
    // Cost: as `build_roots`.
    pub(super) fn build_alternation(self, branches: &[RegexPattern], pkg: Symbol) -> LtmNfa {
        self.build_roots(branches.iter().map(|branch| (branch, pkg)), pkg)
    }

    /// One NFA for several patterns that are measured side by side, each with
    /// the package it is walked in: every one is compiled as `build` compiles a
    /// pattern measured on its own, so the NFA's measurement of a root is that
    /// pattern's own. The rules the roots call are compiled once for all of
    /// them, which is what keeps this NFA the size of the grammar and not the
    /// number of roots times it.
    // Cost: O(s), s = nodes of the result, plus one candidate resolution per
    // distinct rule it can call.
    fn build_roots<'p>(
        mut self,
        patterns: impl ExactSizeIterator<Item = (&'p RegexPattern, Symbol)>,
        root_pkg: Symbol,
    ) -> LtmNfa {
        let mut roots = Vec::with_capacity(patterns.len());
        for (idx, (parsed, sub_pkg)) in patterns.enumerate() {
            let accept = self.push(NfaNode::AcceptAt(idx as u32));
            // A candidate ends in a `Return` of its own, which pops its root
            // frame and lands on `accept`: threads of different candidates
            // then never meet at one node (a node reached with several stacks
            // in one position is the slow case of `Seen`).
            let ret = self.push(NfaNode::Return);
            let entry = self.build_pattern(parsed, sub_pkg, false, true, ret);
            roots.push(NfaRoot { entry, accept });
        }
        LtmNfa::new(self.nodes, 0, roots, root_pkg)
    }

    fn push(&mut self, node: NfaNode) -> u32 {
        self.nodes.push(node);
        (self.nodes.len() - 1) as u32
    }

    fn fate(&mut self) -> u32 {
        self.push(NfaNode::Fate)
    }

    /// A pattern walked at one level: its own `:i` flag, or one inherited from
    /// a `:i` subrule call. `open` says the pattern is entered where a
    /// literal still counts toward `litlen` (see `regex_ltm_litend`).
    fn build_pattern(
        &mut self,
        pattern: &RegexPattern,
        pkg: Symbol,
        inherited_ic: bool,
        open: bool,
        next: u32,
    ) -> u32 {
        if pattern.ignore_mark {
            let stripped = super::regex_helpers::strip_marks_pattern(pattern);
            return self.build_sub(&stripped, pkg, inherited_ic, SubKind::StripMarks, next);
        }
        let ic = pattern.ignore_case || inherited_ic;
        let mut cont = next;
        if pattern.anchor_end {
            cont = self.push(NfaNode::AtEnd(cont));
        }
        // `open` on entry to each token, computed forwards; the tokens are
        // then built backwards.
        let mut entry = Vec::with_capacity(pattern.tokens.len());
        let mut open = open_at_pattern_start(pattern, open);
        for token in &pattern.tokens {
            entry.push(open);
            open = open_after_token(token, open);
        }
        for (token, &open) in pattern.tokens.iter().zip(&entry).rev() {
            cont = self.build_token(token, pkg, ic, open, cont);
        }
        if pattern.anchor_start {
            cont = self.push(NfaNode::AtStart(cont));
        }
        cont
    }

    /// A region measured by an NFA of its own (see [`SubKind`]).
    fn build_sub(
        &mut self,
        pattern: &RegexPattern,
        pkg: Symbol,
        ic: bool,
        kind: SubKind,
        next: u32,
    ) -> u32 {
        if self.sub_depth >= MAX_SUB_DEPTH {
            return self.fate();
        }
        let nfa = match kind {
            SubKind::StripMarks => self.stripped_region_nfa(pattern, pkg, ic),
            SubKind::Scoped(_) => self.region_nfa(pattern, pkg, ic),
        };
        self.push(NfaNode::Sub { nfa, kind, next })
    }

    fn region_nfa(&mut self, pattern: &RegexPattern, pkg: Symbol, ic: bool) -> Arc<LtmNfa> {
        Arc::new(NfaBuilder::new(self.interp, self.sub_depth + 1).build(pattern, pkg, ic))
    }

    /// The NFA of a `:m` region, kept on its mark-stripped `pattern` when that
    /// calls no rule: every new composition of a grammar builds its protos'
    /// NFAs again, and the regions of their `:m` candidates are the same.
    // Cost: O(1) for a kept NFA; else as `build`.
    fn stripped_region_nfa(
        &mut self,
        pattern: &RegexPattern,
        pkg: Symbol,
        ic: bool,
    ) -> Arc<LtmNfa> {
        if super::regex_prefilter_memo::mentions_subrule(pattern) {
            return self.region_nfa(pattern, pkg, ic);
        }
        let slot = &pattern.engine().stripped_region_nfa;
        if let Some((_, _, nfa)) = slot.get().filter(|(p, i, _)| (*p, *i) == (pkg, ic)) {
            return Arc::clone(nfa);
        }
        let nfa = self.region_nfa(pattern, pkg, ic);
        // A slot another package filled first stays its own.
        let _ = slot.set((pkg, ic, Arc::clone(&nfa)));
        nfa
    }

    fn build_token(
        &mut self,
        token: &RegexToken,
        pkg: Symbol,
        ic: bool,
        open: bool,
        next: u32,
    ) -> u32 {
        // A literal from a runtime interpolation and a `** {code}` count are
        // fates (ADR-0022 Slice 5; `'a' ** {3} % ','` measures 0 in `raku`).
        if token.from_runtime_interpolation || matches!(token.quant, RegexQuant::RepeatCode(_)) {
            return self.fate();
        }
        let (min, max) = match token.quant {
            RegexQuant::One if token.separator.is_none() => {
                if calls_core_method(token) {
                    return self.fate();
                }
                if let Some([first, more]) = plain_ident_call(token) {
                    let more = self.build_token(more, pkg, ic, false, next);
                    return self.build_atom(&first.atom, pkg, ic, false, more);
                }
                let open = open && token_keeps_open(token);
                return self.build_atom(&token.atom, pkg, ic, open, next);
            }
            RegexQuant::One => (1, Some(1)),
            RegexQuant::ZeroOrOne => (0, Some(1)),
            RegexQuant::ZeroOrMore => (0, None),
            RegexQuant::OneOrMore => (1, None),
            RegexQuant::Repeat(min, max) => (min, max),
            RegexQuant::RepeatCode(_) => unreachable!("handled above"),
        };
        // `** 2..1` throws when matched for real; it has no prefix. Neither
        // has `** 0`: raku's prefix ends there.
        if max.is_some_and(|max| max == 0 || min > max) {
            return self.fate();
        }
        self.build_counted(token, pkg, ic, (min, max), next)
    }

    /// `min..max` iterations of `token`'s atom, with its separator between
    /// iterations and, for `%%`, optionally after the last one.
    fn build_counted(
        &mut self,
        token: &RegexToken,
        pkg: Symbol,
        ic: bool,
        (min, max): (usize, Option<usize>),
        next: u32,
    ) -> u32 {
        let (min, max, cut_short) =
            if self.nodes.len() > UNROLL_BUDGET && (min > 1 || max.is_some_and(|m| m > 1)) {
                (min.min(1), None, false)
            } else {
                (
                    min.min(MAX_UNROLL),
                    max.filter(|&max| max <= MAX_UNROLL),
                    min > MAX_UNROLL,
                )
            };
        let later = if token.separator.is_some() {
            Unit::SepAtom
        } else {
            Unit::Atom
        };
        // Where a path goes once it has done at least one iteration and stops.
        let done = match token.separator.as_ref() {
            Some(sep) if sep.allow_trailing => {
                let trailing = self.build_pattern(&sep.pattern, pkg, false, false, next);
                self.push(NfaNode::Split(vec![trailing, next]))
            }
            _ => next,
        };
        // A minimum past `MAX_UNROLL`: the prefix ends after the copies built.
        if cut_short {
            let fate = self.fate();
            let mut after = fate;
            for i in (0..min).rev() {
                let unit = if i == 0 { Unit::Atom } else { later };
                after = self.build_unit(unit, token, pkg, ic, after);
            }
            return after;
        }
        let exit = |iterations: usize| if iterations == 0 { next } else { done };
        match max {
            Some(max) => {
                // `after[i]`: the node reached after `i` iterations.
                let mut after = exit(max);
                for i in (0..max).rev() {
                    let unit = if i == 0 { Unit::Atom } else { later };
                    let more = self.build_unit(unit, token, pkg, ic, after);
                    after = if i >= min {
                        self.push(NfaNode::Split(vec![more, exit(i)]))
                    } else {
                        more
                    };
                }
                after
            }
            None => {
                // The loop after at least one iteration: another one, or stop.
                let lp = self.push(NfaNode::Split(Vec::new()));
                let again = self.build_unit(later, token, pkg, ic, lp);
                self.nodes[lp as usize] = NfaNode::Split(vec![again, done]);
                if min == 0 {
                    let first = self.build_unit(Unit::Atom, token, pkg, ic, lp);
                    return self.push(NfaNode::Split(vec![first, next]));
                }
                let mut after = lp;
                for i in (0..min).rev() {
                    let unit = if i == 0 { Unit::Atom } else { later };
                    after = self.build_unit(unit, token, pkg, ic, after);
                }
                after
            }
        }
    }

    fn build_unit(
        &mut self,
        unit: Unit,
        token: &RegexToken,
        pkg: Symbol,
        ic: bool,
        next: u32,
    ) -> u32 {
        // A quantified atom is never open (`method quant`).
        let atom = if calls_core_method(token) {
            self.fate()
        } else if let Some([first, more]) = plain_ident_call(token) {
            let more = self.build_token(more, pkg, ic, false, next);
            self.build_atom(&first.atom, pkg, ic, false, more)
        } else {
            self.build_atom(&token.atom, pkg, ic, false, next)
        };
        match (unit, token.separator.as_ref()) {
            (Unit::SepAtom, Some(sep)) => self.build_pattern(&sep.pattern, pkg, false, false, atom),
            _ => atom,
        }
    }

    fn build_atom(
        &mut self,
        atom: &RegexAtom,
        pkg: Symbol,
        ic: bool,
        open: bool,
        next: u32,
    ) -> u32 {
        match ltm_atom_mode(atom) {
            // A rule's leading `<.ws>` is transparent at the start of the
            // subject (`ltm_leading_ws_is_transparent`); that is decided per
            // position.
            LtmAtomMode::Terminate if is_ws_atom(atom) => {
                return self.push(NfaNode::WsLead {
                    lead: open,
                    atom: Box::new(atom.clone()),
                    pkg,
                    ic,
                    next,
                });
            }
            LtmAtomMode::Terminate => return self.fate(),
            // `<?before X>` measures `X`, then ends the path.
            LtmAtomMode::TerminateAfter(inner) => {
                let fate = self.fate();
                return self.build_pattern(inner, pkg, false, false, fate);
            }
            LtmAtomMode::SkipZeroWidth => return next,
            LtmAtomMode::Normal => {}
        }
        match atom {
            RegexAtom::Group(pattern) => self.build_pattern(pattern, pkg, false, open, next),
            // A capture is a `subcapture`, which closes `litlen`.
            RegexAtom::CaptureGroup(pattern) | RegexAtom::CaptureIsolatedGroup(pattern) => {
                self.build_pattern(pattern, pkg, false, false, next)
            }
            RegexAtom::CaptureIsolatedGroupScoped(pattern, scope) => self.build_sub(
                pattern,
                pkg,
                false,
                SubKind::Scoped(Arc::new(scope.as_ref().clone())),
                next,
            ),
            RegexAtom::Alternation(alternatives) => {
                let branches = alternatives
                    .iter()
                    .map(|alt| self.build_pattern(alt, pkg, false, open, next))
                    .collect();
                self.push(NfaNode::Split(branches))
            }
            // ADR-0022 §4.2: the first branch, plus an ε bypass.
            RegexAtom::SequentialAlternation(alternatives) => match alternatives.first() {
                Some(first) => {
                    let first = self.build_pattern(first, pkg, false, false, next);
                    self.push(NfaNode::SeqAlt(vec![first, next]))
                }
                None => next,
            },
            // `<?{ }>` is a zero-width pass; a plain block is a fate (ADR-0009).
            RegexAtom::CodeAssertion { is_assertion, .. } => {
                if *is_assertion {
                    next
                } else {
                    self.fate()
                }
            }
            RegexAtom::CaptureStartMarker | RegexAtom::CaptureEndMarker => next,
            RegexAtom::GoalMatch { goal, inner, .. } => {
                let goal = self.build_pattern(goal, pkg, false, false, next);
                self.build_pattern(inner, pkg, false, false, goal)
            }
            RegexAtom::Named(name) => self.build_subrule(atom, name, pkg, ic, next),
            // Everything else consumes one grapheme-sized unit or is a
            // zero-width test: one end at most.
            _ => {
                let kind = match atom {
                    RegexAtom::Literal(_)
                    | RegexAtom::LiteralGrapheme(_)
                    | RegexAtom::Any
                    | RegexAtom::CharClass(_)
                    | RegexAtom::Newline
                    | RegexAtom::NotNewline
                    | RegexAtom::UnicodeProp { .. }
                    | RegexAtom::CompositeClass { .. } => LeafKind::Consume,
                    _ => LeafKind::Probe,
                };
                // An open literal is one of NQP's `_LL` edges.
                let ll =
                    open && matches!(atom, RegexAtom::Literal(_) | RegexAtom::LiteralGrapheme(_));
                self.push(NfaNode::Leaf {
                    atom: Box::new(atom.clone()),
                    pkg,
                    ic,
                    kind,
                    ll,
                    next,
                })
            }
        }
    }

    /// A `<name>` call: a call into the rule's procedure (a proto's every
    /// candidate), a call resolved at run time, a builtin left to the
    /// matcher, or a fate (ADR-0125 §3).
    fn build_subrule(
        &mut self,
        atom: &RegexAtom,
        name: &NamedAtom,
        pkg: Symbol,
        ic: bool,
        next: u32,
    ) -> u32 {
        let spec = name.spec().clone();
        // `<::(…)>`: the name is computed by user code. Rakudo's NFA has no
        // name to inline there and puts a fate.
        if spec.lookup_name == "::" {
            return self.fate();
        }
        // `<&re>` and `<$re>` call a code object at run time, not a rule of the
        // grammar by name: Rakudo's NFA puts a fate there (verified against
        // `raku`: `/ [ 'ab' | <&three> ] /` with `my regex three { 'abc' }`
        // matches "ab" of "abcd").
        // A lexical rule under its qualified name (`<c=.G::&c>`,
        // `lexical_tokens`, `regex_held_rules`) was written `<c>`.
        if crate::runtime::regex::regex_lexical_ref::may_name_lexical_regex(&spec)
            && !spec.lookup_name.contains("::&")
            && !spec.lookup_name.starts_with(super::regex_code_interp::LISTED_REGEX)
        {
            return self.fate();
        }
        // A regex of an interpolated list is measured by its own prefix. Its
        // name stands for another regex at each interpolation.
        if spec.lookup_name.starts_with(super::regex_code_interp::LISTED_REGEX) {
            return self.push(NfaNode::DynCall {
                atom: Box::new(atom.clone()),
                pkg,
                ic,
                next,
            });
        }
        // A body whose parse depends on runtime values is re-parsed per call,
        // so it is resolved when the measurement reaches it.
        let stable = self
            .interp
            .rule_body_edges_are_generation_stable(&spec.lookup_name, pkg);
        record_body_stable(&spec.lookup_name, pkg, stable);
        if !stable {
            return self.push(NfaNode::DynCall {
                atom: Box::new(atom.clone()),
                pkg,
                ic,
                next,
            });
        }
        let candidates = self.interp.resolve_parsed_spec_candidates_in_pkg(&spec, pkg);
        record_candidates(&spec, pkg, candidates.as_ref());
        let Some(candidates) = candidates else {
            return self.push(NfaNode::DynCall {
                atom: Box::new(atom.clone()),
                pkg,
                ic,
                next,
            });
        };
        if candidates.is_empty() {
            // A plain method of the grammar is user code with no NFA: a fate,
            // as in Rakudo. Anything else is a builtin assertion (`<ident>`,
            // `<alpha>`, ...) the plural matcher answers at simulation time.
            let overloads = self
                .interp
                .types.registry()
                .user_method_overloads(pkg.as_str(), &spec.lookup_name)
                .is_some();
            record_method_overload(pkg, &spec.lookup_name, overloads);
            let core_method = matches!(spec.lookup_name.as_str(), "alpha" | "ident");
            if overloads || (core_method && *name != spec.lookup_name.as_str()) {
                return self.fate();
            }
            return self.push(NfaNode::Leaf {
                atom: Box::new(atom.clone()),
                pkg,
                ic,
                kind: LeafKind::Plural,
                ll: false,
                next,
            });
        }
        // Arguments are ignored, as in Rakudo's NFA: a parameter the body
        // interpolates is a runtime value there, which is a fate.
        let body = self.procedure(spec.lookup_sym, pkg, ic, &candidates);
        self.push(NfaNode::Call {
            name: spec.lookup_sym,
            body,
            ret: next,
        })
    }

    /// The entry of the procedure for rule `name` looked up in `pkg`, with
    /// its body compiled on first use. A proto is the union of its
    /// candidates, as in Rakudo's NFA (#9643); a candidate's `<sym>` was
    /// already rewritten to its own sym text when the body was resolved
    /// (`replace_sym_assertions`).
    fn procedure(
        &mut self,
        name: Symbol,
        pkg: Symbol,
        ic: bool,
        candidates: &[ParsedTokenCandidate],
    ) -> u32 {
        if let Some(&entry) = self.procs.get(&(name, pkg, ic)) {
            return entry;
        }
        // Registered before the body is built: a recursive call inside it
        // calls this same entry.
        let entry = self.push(NfaNode::Split(Vec::new()));
        self.procs.insert((name, pkg, ic), entry);
        let ret = self.ret;
        let bodies = candidates
            .iter()
            .map(|(parsed, sub_pkg, _, _)| self.build_pattern(parsed, *sub_pkg, ic, true, ret))
            .collect();
        self.nodes[entry as usize] = NfaNode::Split(bodies);
        entry
    }
}

/// Whether `token` calls the built-in `alpha` as a method: `<.alpha>`,
/// `<x=alpha>`, `$<x>=<alpha>`. Only the plain `<alpha>` and `<ident>` have an
/// edge in Rakudo's NFA; the other built-in classes have one in any spelling.
/// (`<x=alpha>` and a token of the grammar by that name are
/// [`RegexAtom::Named`], see `build_subrule`. `<.ident>` is a group that starts
/// with an `<.alpha>`.)
// Cost: O(1).
fn calls_core_method(token: &RegexToken) -> bool {
    let RegexAtom::CharClass(class) = &token.atom else {
        return false;
    };
    let plain = token.named_capture.as_deref() == Some("alpha");
    !class.negated
        && matches!(&class.items[..], [ClassItem::NamedBuiltin(n)] if n == "alpha")
        && (!plain || token.secondary_named_capture.is_some())
}

/// The two tokens, an alpha and the rest, that the plain call `<ident>` of the
/// built-in stands for.
// Cost: O(1).
fn plain_ident_call(token: &RegexToken) -> Option<[&RegexToken; 2]> {
    let RegexAtom::Group(pattern) = &token.atom else {
        return None;
    };
    let plain = token.subrule_call_capture
        && token.named_capture.as_deref() == Some("ident")
        && token.secondary_named_capture.is_none();
    match &pattern.tokens[..] {
        [first, more] if plain => Some([first, more]),
        _ => None,
    }
}

/// `<.ws>` in any of its spellings.
fn is_ws_atom(atom: &RegexAtom) -> bool {
    match atom {
        RegexAtom::WsRule => true,
        RegexAtom::Named(name) => named_lookup_is_ws(name),
        _ => false,
    }
}
