//! "Can this rule re-enter itself *without consuming input*?", answered over
//! the rule call graph restricted to calls made at a rule's start position
//! (#9579).
//!
//! ADR-0073 Slice 2 lets a `<subrule>` call under a ratcheted caller walk the
//! callee with `first_only`: the caller cannot backtrack into it, so only its
//! highest-priority end can ever be used. The eager arm gates that on
//! [`super::regex_subrule_lazy::pattern_is_rule_call_free`], because a
//! `first_only` walk can stop before reaching the branch that would re-enter
//! the rule and so hide a left recursion from the growing-seed loop (see that
//! module). A rule that calls any rule at all — every interior rule of a real
//! grammar — therefore still enumerated its whole end set. For a recursive,
//! ratcheted rule like
//!
//! ```raku
//! token A { '{' [ <A> | . ]*? '}' }
//! ```
//!
//! that is exponential: every `<A>` enumerates every end of the nested `<A>`s
//! it contains, although the caller will only ever use the first.
//!
//! The hazard is re-entering the SAME left-recursion key, i.e. the same rule at
//! the same position. A rule call is only made at the rule's start position
//! when everything before it in the body can match the empty string, so
//! following only those *left* call edges and asking whether the rule's own
//! name comes back decides it. When it cannot, no rule call can consult the
//! seed, and `first_only` is exactly as sound as it is for a rule-call-free
//! body. User code is treated the way `pattern_is_rule_call_free` treats it
//! (it has the same runtime escape), and anything whose target cannot be named
//! answers "may re-enter".
//!
//! Nullability is over-approximated in the safe direction: an atom is taken to
//! consume only when it provably does (a literal, a character class, `.`), so
//! a construct this walk does not model makes more calls "left", never fewer.

use std::cell::RefCell;
use std::collections::VecDeque;

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use super::super::*;
use crate::runtime::regex_types::{RegexAtom, RegexPattern, RegexQuant, RegexToken};

/// A `(package, rule name)` node of the call graph, interned.
type RuleNode = (Symbol, Symbol);

/// The rules one rule can call at its start position.
type LeftCalls = std::sync::Arc<Vec<RuleNode>>;

/// Same ceiling as the full call-graph walk.
const MAX_REACHABLE_RULES: usize = 512;

thread_local! {
    /// `(pkg, name) -> the rules its candidates can call at their start
    /// position`, `None` when some construct's target cannot be named. Keyed
    /// by the token generation like every other call-graph memo.
    static LEFT_CALLS: RefCell<(u64, HashMap<RuleNode, Option<LeftCalls>>)> =
        RefCell::new((0, HashMap::default()));

    /// `(pkg, name) -> proven unable to re-enter itself at the same position`.
    static NO_LEFT_REENTRY: RefCell<(u64, HashMap<RuleNode, bool>)> =
        RefCell::new((0, HashMap::default()));

    /// `(pkg, name) -> may match the empty string` (`true` when not proven
    /// otherwise), keyed by the token generation.
    static RULE_NULLABLE: RefCell<(u64, HashMap<RuleNode, bool>)> =
        RefCell::new((0, HashMap::default()));
}

/// Answers whether a call of `(pkg, rule)` may match the empty string; `true`
/// for a call that passes arguments (its body is built from the values).
type NullableOracle<'a> = dyn FnMut(Symbol, Symbol, bool) -> bool + 'a;

fn token_defs_gen() -> u64 {
    crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed)
}

impl Interpreter {
    /// `true` when no chain of rule calls made at their callers' start
    /// positions leads from `<name>` in `pkg` back to a rule named `name`, so a
    /// call of it can never re-enter its own left-recursion key through a rule
    /// call. `false` means only "not proven".
    // Cost: O(1) expected once memoized for the token generation; the first
    // call per (pkg, name) walks the left cone, O(r * t), r = rules reached,
    // t = tokens in their bodies.
    pub(super) fn subrule_cannot_left_reenter(&mut self, name: Symbol, pkg: Symbol) -> bool {
        let generation = token_defs_gen();
        let key: RuleNode = (pkg, name);
        if let Some(hit) = NO_LEFT_REENTRY.with(|c| {
            let c = c.borrow();
            (c.0 == generation)
                .then(|| c.1.get(&key).copied())
                .flatten()
        }) {
            return hit;
        }
        let verdict = self.left_cone_is_acyclic(key);
        NO_LEFT_REENTRY.with(|c| {
            let mut c = c.borrow_mut();
            if c.0 != generation {
                c.0 = generation;
                c.1.clear();
            }
            c.1.insert(key, verdict);
        });
        verdict
    }

    fn left_cone_is_acyclic(&mut self, start: RuleNode) -> bool {
        let mut seen: HashSet<RuleNode> = HashSet::from_iter([start]);
        let mut queue: VecDeque<RuleNode> = VecDeque::from([start]);
        while let Some(node) = queue.pop_front() {
            let Some(callees) = self.direct_left_calls(node) else {
                return false;
            };
            for callee in callees.iter() {
                if callee.1 == start.1 {
                    return false;
                }
                if seen.len() >= MAX_REACHABLE_RULES {
                    return false;
                }
                if seen.insert(*callee) {
                    queue.push_back(*callee);
                }
            }
        }
        true
    }

    /// The rules the candidates of `node` can call at their start position.
    fn direct_left_calls(&mut self, node: RuleNode) -> Option<std::sync::Arc<Vec<RuleNode>>> {
        let generation = token_defs_gen();
        if let Some(hit) = LEFT_CALLS.with(|c| {
            let c = c.borrow();
            (c.0 == generation)
                .then(|| c.1.get(&node).cloned())
                .flatten()
        }) {
            return hit;
        }
        let computed = self.compute_direct_left_calls(node);
        LEFT_CALLS.with(|c| {
            let mut c = c.borrow_mut();
            if c.0 != generation {
                c.0 = generation;
                c.1.clear();
            }
            c.1.insert(node, computed.clone());
        });
        computed
    }

    fn compute_direct_left_calls(
        &mut self,
        (pkg, name_sym): RuleNode,
    ) -> Option<std::sync::Arc<Vec<RuleNode>>> {
        let bodies = match self.rule_bodies(name_sym.as_str(), name_sym, pkg) {
            RuleBodies::Unknown => return None,
            RuleBodies::Builtin => return Some(std::sync::Arc::new(Vec::new())),
            RuleBodies::Patterns(bodies) => bodies,
        };
        let mut sink = CallSink::default();
        let mut in_progress: HashSet<RuleNode> = HashSet::default();
        let mut nullable = |callee_pkg: Symbol, callee: Symbol, has_args: bool| {
            has_args || self.rule_may_match_empty((callee_pkg, callee), &mut in_progress)
        };
        for (parsed, sub_pkg) in bodies.iter() {
            left_calls_of_pattern(parsed, *sub_pkg, &mut sink, &mut nullable)?;
        }
        self.left_calls_from_sink(sink)
    }

    /// The bodies a call of `name` in `pkg` can run, resolved exactly as the
    /// full call-graph walk resolves a rule.
    // Cost: one candidate resolution (memoized by the resolver).
    fn rule_bodies(&mut self, name: &str, name_sym: Symbol, pkg: Symbol) -> RuleBodies {
        // A rule whose parameters are bound at run time has one body for
        // every argument list; it is the node's body here.
        if let Some(body) = self.runtime_param_rule_body(name, pkg) {
            return match body {
                Some((parsed, sub_pkg)) => RuleBodies::Patterns(vec![(parsed, sub_pkg)]),
                None => RuleBodies::Unknown,
            };
        }
        let candidates = match self.resolve_parsed_token_candidates_in_pkg(name, name_sym, pkg) {
            Some(candidates) => candidates,
            None if self.rule_body_edges_are_generation_stable(name, pkg) => {
                let spec = crate::runtime::regex::regex_resolve::parse_named_regex_lookup_spec(name);
                self.parsed_subrule_candidates(&spec, pkg, &[]).0
            }
            None => return RuleBodies::Unknown,
        };
        if candidates.is_empty() {
            // A builtin assertion calls no user rule; a plain grammar METHOD
            // is arbitrary code.
            return if self.grammar_has_user_method_sym(pkg.as_str(), name_sym) {
                RuleBodies::Unknown
            } else {
                RuleBodies::Builtin
            };
        }
        RuleBodies::Patterns(
            candidates
                .iter()
                .map(|(parsed, sub_pkg, _, _)| (parsed.clone(), *sub_pkg))
                .collect(),
        )
    }

    /// Whether a call of `node` may match the empty string: `false` only when
    /// every body of the rule provably consumes (a literal, a character class,
    /// or a call of a rule that does, before anything else). A rule reached
    /// again while its own answer is being computed (left recursion), a
    /// builtin assertion and anything unresolved answer `true`, the safe side
    /// for the left-call walk (#22243, TestML's grammar: `<LOWER>` is
    /// `regex { <[a..z]> }`, so `<transform_name>` consumes and the calls
    /// after it are not made at the start position).
    // Cost: O(1) expected once memoized for the token generation; the first
    // query walks the left cone of the rule, O(r * t).
    fn rule_may_match_empty(&mut self, node: RuleNode, in_progress: &mut HashSet<RuleNode>) -> bool {
        let generation = token_defs_gen();
        if let Some(hit) = RULE_NULLABLE.with(|c| {
            let c = c.borrow();
            (c.0 == generation)
                .then(|| c.1.get(&node).copied())
                .flatten()
        }) {
            return hit;
        }
        if !in_progress.insert(node) {
            return true;
        }
        let verdict = match self.rule_bodies(node.1.as_str(), node.1, node.0) {
            RuleBodies::Unknown | RuleBodies::Builtin => true,
            RuleBodies::Patterns(bodies) => {
                let mut sink = CallSink::default();
                let mut nullable = false;
                for (parsed, sub_pkg) in bodies.iter() {
                    let mut oracle = |callee_pkg: Symbol, callee: Symbol, has_args: bool| {
                        has_args || self.rule_may_match_empty((callee_pkg, callee), in_progress)
                    };
                    match left_calls_of_pattern(parsed, *sub_pkg, &mut sink, &mut oracle) {
                        Some(false) => {}
                        _ => {
                            nullable = true;
                            break;
                        }
                    }
                }
                nullable
            }
        };
        in_progress.remove(&node);
        RULE_NULLABLE.with(|c| {
            let mut c = c.borrow_mut();
            if c.0 != generation {
                c.0 = generation;
                c.1.clear();
            }
            c.1.insert(node, verdict);
        });
        verdict
    }

    /// The edges `sink` collected. A call with arguments is an edge to the
    /// callee's body only when that body is the same for every argument list:
    /// a rule whose parameters are bound at run time (`regex_rule_params`).
    /// Any other callee's body is built from the values, so its calls are
    /// unknown here.
    // Cost: O(e log e), e = the edges; O(1) expected per argument call.
    fn left_calls_from_sink(&mut self, sink: CallSink) -> Option<LeftCalls> {
        for &(callee_pkg, callee) in &sink.arg_calls {
            self.runtime_rule_params(callee.as_str(), callee_pkg)?;
        }
        let mut out = sink.calls;
        out.extend(sink.arg_calls);
        out.sort_by_key(|(pkg, name)| (pkg.id(), name.id()));
        out.dedup();
        Some(std::sync::Arc::new(out))
    }
}

/// What a rule call can run (see `Interpreter::rule_bodies`).
enum RuleBodies {
    /// Something whose calls cannot be named (a grammar method, an unresolved rule).
    Unknown,
    /// A builtin assertion: calls no user rule.
    Builtin,
    /// The candidates' patterns, each with the package it matches in.
    Patterns(Vec<(std::sync::Arc<RegexPattern>, Symbol)>),
}

/// The calls a body makes at its start position, split by whether the call
/// passes arguments (see `compute_direct_left_calls`).
#[derive(Default)]
struct CallSink {
    calls: Vec<RuleNode>,
    arg_calls: Vec<RuleNode>,
}

/// Append the rules `pattern` can call before it has consumed anything.
/// Returns whether the whole pattern may match the empty string, or `None`
/// when a construct's target cannot be named.
fn left_calls_of_pattern(
    pattern: &RegexPattern,
    pkg: Symbol,
    out: &mut CallSink,
    nullable: &mut NullableOracle<'_>,
) -> Option<bool> {
    for token in &pattern.tokens {
        if !left_calls_of_token(token, pkg, out, nullable)? {
            return Some(false);
        }
    }
    Some(true)
}

/// [`left_calls_of_pattern`] for one quantified token: returns whether the
/// token may match the empty string.
fn left_calls_of_token(
    token: &RegexToken,
    pkg: Symbol,
    out: &mut CallSink,
    nullable: &mut NullableOracle<'_>,
) -> Option<bool> {
    let atom_nullable = left_calls_of_atom(&token.atom, pkg, out, nullable)?;
    // A separator is matched after one atom, so it is at the start position
    // only when the atom can match empty.
    if atom_nullable && let Some(sep) = &token.separator {
        left_calls_of_pattern(&sep.pattern, pkg, out, nullable)?;
    }
    let quant_nullable = match &token.quant {
        RegexQuant::One | RegexQuant::OneOrMore => false,
        RegexQuant::Repeat(min, _) => *min == 0,
        RegexQuant::ZeroOrMore | RegexQuant::ZeroOrOne | RegexQuant::RepeatCode(_) => true,
    };
    Some(atom_nullable || quant_nullable)
}

/// [`left_calls_of_pattern`] for one atom: returns whether the atom may match
/// the empty string.
fn left_calls_of_atom(
    atom: &RegexAtom,
    pkg: Symbol,
    out: &mut CallSink,
    nullable: &mut NullableOracle<'_>,
) -> Option<bool> {
    match atom {
        // Always consume one character (or grapheme) and call nothing.
        RegexAtom::Literal(_)
        | RegexAtom::LiteralGrapheme(_)
        | RegexAtom::Any
        | RegexAtom::CharClass(_)
        | RegexAtom::NotNewline => Some(false),
        // Consume, but a predicate argument is user code — harmless here, as
        // for `pattern_is_rule_call_free`.
        RegexAtom::UnicodeProp { .. } => Some(false),
        // Zero-width, or of a width this walk does not model: treated as
        // possibly empty so the walk goes on past them.
        RegexAtom::Newline
        | RegexAtom::ZeroWidth
        | RegexAtom::UnicodePropAssert { .. }
        | RegexAtom::CaptureStartMarker
        | RegexAtom::CaptureEndMarker
        | RegexAtom::CompositeClass { .. }
        | RegexAtom::LeftWordBoundary
        | RegexAtom::RightWordBoundary
        | RegexAtom::WordBoundary { .. }
        | RegexAtom::WithinWord { .. }
        | RegexAtom::StartOfLine
        | RegexAtom::EndOfLine
        | RegexAtom::EndOfString
        | RegexAtom::StartOfString
        | RegexAtom::Backref(_)
        | RegexAtom::NamedBackref(_)
        | RegexAtom::VarInterp(_)
        | RegexAtom::VarInterpMarkless(_)
        // `$( … )` / `@( … )` yield a pattern the same way `$x` does, and are
        // treated as `$x` is: a value that names a rule which re-enters this
        // one at the same position is not modelled (#13461).
        | RegexAtom::CodeInterp { .. }
        | RegexAtom::QqInterp { .. }
        | RegexAtom::SameAssertion { .. }
        | RegexAtom::AtPosition(..)
        | RegexAtom::TildeMarker
        | RegexAtom::CodeAssertion { .. }
        | RegexAtom::VarDecl { .. } => Some(true),
        RegexAtom::Group(p)
        | RegexAtom::CaptureGroup(p)
        | RegexAtom::CaptureIsolatedGroup(p)
        | RegexAtom::CaptureIsolatedGroupScoped(p, _) => left_calls_of_pattern(p, pkg, out, nullable),
        RegexAtom::Alternation(alts)
        | RegexAtom::SequentialAlternation(alts)
        | RegexAtom::Conjunction(alts) => {
            let mut any_nullable = false;
            for alt in alts {
                any_nullable |= left_calls_of_pattern(alt, pkg, out, nullable)?;
            }
            Some(any_nullable)
        }
        RegexAtom::Lookaround {
            pattern, is_behind, ..
        } => {
            if *is_behind {
                // A look-behind matches its pattern at EARLIER positions, where
                // an enclosing activation of any rule may be live: every call
                // in it counts.
                all_calls_of_pattern(pattern, pkg, out, nullable)?;
            } else {
                left_calls_of_pattern(pattern, pkg, out, nullable)?;
            }
            Some(true)
        }
        RegexAtom::GoalMatch { goal, inner, .. } => {
            let inner_nullable = left_calls_of_pattern(inner, pkg, out, nullable)?;
            if inner_nullable {
                left_calls_of_pattern(goal, pkg, out, nullable)
            } else {
                Some(false)
            }
        }
        RegexAtom::WsRule => {
            // `<.ws>` dispatches to whatever `ws` the grammar resolves to.
            out.calls.push((pkg, Symbol::intern("ws")));
            Some(true)
        }
        RegexAtom::Named(name) => {
            let spec = name.spec();
            if spec.lookup_name == "::" {
                return None;
            }
            // `<!>` (and every form the parser folds into it) never matches
            // and calls nothing: nothing after it is reached, at the start
            // position or anywhere (TestML's `token NEVER { <!> }`).
            if spec.lookup_name == "!" {
                return Some(false);
            }
            if spec.lookup_name.is_empty()
                || !spec
                    .lookup_name
                    .chars()
                    .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | ':'))
            {
                return None;
            }
            let has_args = !spec.arg_exprs.is_empty();
            if has_args {
                out.arg_calls.push((pkg, spec.lookup_sym));
            } else {
                out.calls.push((pkg, spec.lookup_sym));
            }
            Some(nullable(pkg, spec.lookup_sym, has_args))
        }
        RegexAtom::ClosureInterpolation { .. }
        | RegexAtom::VarAssertion(_)
        | RegexAtom::RecurseSelf(_) => None,
    }
}

/// Every rule `pattern` can call, wherever it calls it.
fn all_calls_of_pattern(
    pattern: &RegexPattern,
    pkg: Symbol,
    out: &mut CallSink,
    nullable: &mut NullableOracle<'_>,
) -> Option<()> {
    for token in &pattern.tokens {
        left_calls_of_atom_everywhere(&token.atom, pkg, out, nullable)?;
        if let Some(sep) = &token.separator {
            all_calls_of_pattern(&sep.pattern, pkg, out, nullable)?;
        }
    }
    Some(())
}

/// Every call inside `atom`: its left calls, plus the calls of every token
/// after the first in each sub-pattern.
fn left_calls_of_atom_everywhere(
    atom: &RegexAtom,
    pkg: Symbol,
    out: &mut CallSink,
    nullable: &mut NullableOracle<'_>,
) -> Option<()> {
    match atom {
        RegexAtom::Group(p)
        | RegexAtom::CaptureGroup(p)
        | RegexAtom::CaptureIsolatedGroup(p)
        | RegexAtom::CaptureIsolatedGroupScoped(p, _)
        | RegexAtom::Lookaround { pattern: p, .. } => all_calls_of_pattern(p, pkg, out, nullable),
        RegexAtom::Alternation(alts)
        | RegexAtom::SequentialAlternation(alts)
        | RegexAtom::Conjunction(alts) => {
            for alt in alts {
                all_calls_of_pattern(alt, pkg, out, nullable)?;
            }
            Some(())
        }
        RegexAtom::GoalMatch { goal, inner, .. } => {
            all_calls_of_pattern(inner, pkg, out, nullable)?;
            all_calls_of_pattern(goal, pkg, out, nullable)
        }
        other => left_calls_of_atom(other, pkg, out, nullable).map(|_| ()),
    }
}
