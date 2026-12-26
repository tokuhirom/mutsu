//! ADR-0073 Slice 2: "can this rule reach itself?", answered over the rule
//! call graph.
//!
//! An eager `<subrule>` call (`regex_lr_seed`) carries the left-recursion
//! growing-seed loop, which discovers that a rule is left-recursive at a
//! position by *evaluating* its candidates and then checking whether the seed
//! was consulted. Every call pays for the key's activation unless it is proven
//! dead weight, which this module decides.
//!
//! A rule's key is re-entered only by a *call* to a rule of the same name, so
//! walking the call graph from `(pkg, name)` and asking whether `name` appears
//! again in the reachable set decides it exactly. Anything the walk cannot
//! resolve — a rule call with arguments, `<::(EXPR)>` indirection, `<{ ... }>`,
//! `<~~>`, a name that resolves to a grammar *method* rather than to a rule, a
//! body whose pattern is not static enough to resolve at all — is answered
//! "may re-enter", so the verdict is a sound under-approximation of safety:
//! `true` means proven safe, `false` means only "not proven".
//!
//! An embedded `{ ... }` / `<?{ ... }>` block is arbitrary user code and could
//! re-enter the same rule at the same position by hand, so the walk also
//! reports whether the cone runs user code *at all*
//! ([`DirectCalls::runs_user_code`]): a cone with no reachable call to its own
//! name AND no user code in it cannot re-enter its key by any route, so the
//! activation the key exists for can be skipped outright
//! ([`Interpreter::subrule_needs_no_lr_bookkeeping`]).

use std::cell::RefCell;
// These memo tables are Fx-hashed rather than SipHash-hashed — a grammar rule
// name is not adversarial input (<https://github.com/tokuhirom/mutsu/issues/7576>).
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::VecDeque;

use super::super::*;
use crate::runtime::regex_types::{RegexAtom, RegexPattern};

/// A `(package, rule name)` node of the call graph, interned: the walk hashes,
/// compares and stores these by the thousand, and a `(String, String)` node
/// allocated twice per edge just to be compared once
/// ([#7576](https://github.com/tokuhirom/mutsu/issues/7576)).
type RuleNode = (Symbol, Symbol);

/// Ceiling on the reachable set. A grammar with more rules than this in one
/// call cone is answered "not proven" rather than walked further — the
/// analysis exists to save work, not to spend it.
const MAX_REACHABLE_RULES: usize = 512;

/// What one rule's candidates dispatch to, as far as the walk can name it.
pub(super) struct DirectCalls {
    /// The rules every candidate calls directly.
    callees: Vec<RuleNode>,
    /// Some atom in one of the candidates runs user code — a `{ ... }` /
    /// `<?{ ... }>` block, a `:my $x = ...` declaration, a `** { ... }`
    /// quantifier bound, a `<:prop(...)>` property predicate. That code can
    /// call any rule by hand, so it is an edge the walk cannot name, and the
    /// left-recursion gate refuses a cone that has it.
    runs_user_code: bool,
}

/// Why the walk could not prove a rule's call cone free of re-entry.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ConeDecline {
    /// The rule really is part of a call cycle. Left recursion is why the
    /// growing-seed loop exists.
    ReentersOwnName,
    /// Some rule in the call cone is a plain grammar METHOD — arbitrary user
    /// code, whose dispatch targets are not a property of the token
    /// generation.
    CalleeIsMethod,
    /// Some rule in the call cone splices a value into its own pattern text
    /// outside a `{ ... }` code block, so its call edges are not stable across
    /// attempts.
    CalleeInterpolates,
    /// Some rule in the call cone contains a construct
    /// (`<{ ... }>` closure interpolation, `<~~>`, ...) whose dispatch target
    /// `collect_pattern_calls` will not name.
    CalleeEdgeUnresolvable,
    /// The reachable set hit [`MAX_REACHABLE_RULES`].
    ReachableSetTooLarge,
}

thread_local! {
    /// `(name, pkg) -> the rules its candidates call directly`, or the reason
    /// some construct in one of them cannot be resolved. Same generation key.
    #[allow(clippy::type_complexity)]
    static DIRECT_CALLS: RefCell<(
        u64,
        HashMap<RuleNode, Result<std::sync::Arc<DirectCalls>, ConeDecline>>,
    )> = RefCell::new((0, HashMap::default()));

}

fn token_defs_gen() -> u64 {
    crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed)
}

impl Interpreter {
    /// The walk itself, reporting both facts it can establish about the cone:
    /// why the key may be re-entered (`None` = proven unreachable), and whether
    /// no rule in the cone runs user code. The second is only meaningful
    /// alongside a `None` first — an aborted walk answers `false` rather than
    /// guessing at the part it never reached. Reaching a rule named `name`
    /// again ends the walk with `ReentersOwnName`.
    fn cone_walk(&mut self, name: &str, pkg: Symbol) -> (Option<ConeDecline>, bool) {
        let name_sym = Symbol::intern(name);
        let start: RuleNode = (pkg, name_sym);
        let mut seen: HashSet<RuleNode> = HashSet::from_iter([start]);
        let mut queue: VecDeque<RuleNode> = VecDeque::from([start]);
        let mut code_free = true;
        while let Some((cur_pkg, cur_name)) = queue.pop_front() {
            let calls = match self.direct_rule_calls(cur_name.as_str(), cur_pkg) {
                Ok(calls) => calls,
                Err(reason) => return (Some(reason), false),
            };
            code_free &= !calls.runs_user_code;
            for callee in calls.callees.iter() {
                // Reaching the starting NAME again closes the loop the
                // growing-seed algorithm exists for.
                if callee.1 == name_sym {
                    return (Some(ConeDecline::ReentersOwnName), false);
                }
                if seen.len() >= MAX_REACHABLE_RULES {
                    return (Some(ConeDecline::ReachableSetTooLarge), false);
                }
                if seen.insert(*callee) {
                    queue.push_back(*callee);
                }
            }
        }
        (None, code_free)
    }

    /// The rules every candidate of `<name>` in `pkg` calls directly, or `None`
    /// when the answer is not knowable for the whole token generation — either
    /// because a candidate contains a construct whose dispatch target is not
    /// static, or because the body is re-parsed per call and so could gain an
    /// edge between two attempts. Both are cached: a "not knowable" verdict is
    /// as stable as a known edge set, and re-deciding it per call is what made
    /// this analysis cost more than it saved.
    fn direct_rule_calls(
        &mut self,
        name: &str,
        pkg: Symbol,
    ) -> Result<std::sync::Arc<DirectCalls>, ConeDecline> {
        let generation = token_defs_gen();
        let key: RuleNode = (pkg, Symbol::intern(name));
        if let Some(hit) = DIRECT_CALLS.with(|c| {
            let c = c.borrow();
            (c.0 == generation)
                .then(|| c.1.get(&key).cloned())
                .flatten()
        }) {
            return hit;
        }
        // The memoized resolver only answers for candidates whose pattern text
        // is static ANYWHERE, which a `{ $n++ }` block alone is enough to spoil.
        // When it declines, fall back to the same per-call resolution the
        // matcher itself uses — but only when the sole reason the body is
        // non-static lives inside a code block, because parse-time interpolation
        // treats those as opaque (`interpolate_bound_regex_scalars`). A body
        // that really does splice a value in is answered `None`.
        let computed =
            match self.resolve_parsed_token_candidates_in_pkg(name, Symbol::intern(name), pkg) {
                Some(candidates) => {
                    let raw_empty = candidates.is_empty();
                    self.rule_calls_of(name, pkg, &candidates, raw_empty)
                }
                None if self.rule_body_edges_are_generation_stable(name, pkg) => {
                    let spec = crate::runtime::regex::regex_resolve::parse_named_regex_lookup_spec(name);
                    let (candidates, raw_empty) = self.parsed_subrule_candidates(&spec, pkg, &[]);
                    self.rule_calls_of(name, pkg, &candidates, raw_empty)
                }
                None => Err(ConeDecline::CalleeInterpolates),
            };
        DIRECT_CALLS.with(|c| {
            let mut c = c.borrow_mut();
            if c.0 != generation {
                c.0 = generation;
                c.1.clear();
            }
            c.1.insert(key, computed.clone());
        });
        computed
    }

    /// The direct call edges of one already-resolved candidate list.
    fn rule_calls_of(
        &mut self,
        name: &str,
        pkg: Symbol,
        candidates: &[super::regex_token_resolve::ParsedTokenCandidate],
        raw_empty: bool,
    ) -> Result<std::sync::Arc<DirectCalls>, ConeDecline> {
        if raw_empty || candidates.is_empty() {
            // No token/regex/rule answers to this name here. It is either a
            // builtin assertion or character class (`<alpha>`, `<ws>` with no
            // grammar override, `<sym>`), which cannot dispatch to a user rule,
            // or a plain grammar METHOD — arbitrary user code, so unknowable.
            return if self.grammar_has_user_method(pkg.as_str(), name) {
                Err(ConeDecline::CalleeIsMethod)
            } else {
                Ok(std::sync::Arc::new(DirectCalls {
                    callees: Vec::new(),
                    runs_user_code: false,
                }))
            };
        }
        let mut out = DirectCalls {
            callees: Vec::new(),
            runs_user_code: false,
        };
        for (parsed, sub_pkg, _, _) in candidates.iter() {
            // A candidate's own body resolves its unqualified subrule
            // references against the package that DEFINED it, not against the
            // caller's — the same rule `subrule_candidate_ends` matches under.
            if !collect_pattern_calls(parsed, *sub_pkg, &mut out) {
                return Err(ConeDecline::CalleeEdgeUnresolvable);
            }
        }
        // Sorted by interned id, not lexicographically: the order is only a
        // means to `dedup`, and comparing two `u32`s beats resolving four
        // strings.
        out.callees.sort_by_key(|(pkg, name)| (pkg.id(), name.id()));
        out.callees.dedup();
        Ok(std::sync::Arc::new(out))
    }
}

impl Interpreter {
    /// May a `<name>` call in `pkg` skip its left-recursion activation
    /// entirely?
    ///
    /// The activation exists so that a re-entry of the same `(name, args,
    /// position)` key reads a growing seed instead of recursing forever. Two
    /// things have to hold for it to be dead weight, and both are properties of
    /// the call cone rather than of this call:
    ///
    /// * nothing reachable from `(pkg, name)` calls a rule of the same *name* —
    ///   the key carries no package, so the walk's name-only comparison is
    ///   exactly the right question;
    /// * no rule in the cone runs user code, which could name one by hand and
    ///   is the case the callers' runtime escapes exist for.
    ///
    /// A live activation of the same name elsewhere on the stack answers `false`
    /// without consulting any of it — see
    /// [`super::regex_lr_state::lr_skip_verdict`]. The result is that the skip
    /// is not an approximation: in every state where it applies, the three map
    /// operations it replaces would have created an entry, read `false` from
    /// it, and removed it again.
    ///
    /// CALLERS MUST HAVE RULED OUT A CUSTOM-HOW GRAMMAR — one routes dispatch
    /// through a user `find_method`, so the call graph is not what runs. The
    /// call site already knows the answer (the eager call binds it for its own
    /// dispatch attempt), and asking again here would take a registry read lock per `<subrule>` call
    /// for a fact that is not even memoizable: a custom-HOW grammar can be
    /// declared after a verdict is cached, and `TOKEN_DEFS_GEN` is not what
    /// tracks it.
    #[inline]
    pub(super) fn subrule_needs_no_lr_bookkeeping(&mut self, name: Symbol, pkg: Symbol) -> bool {
        let generation = token_defs_gen();
        match super::regex_lr_state::lr_skip_verdict(name, pkg, generation) {
            Some(hit) => hit,
            None => self.compute_lr_bookkeeping_verdict(name, pkg, generation),
        }
    }

    /// [`Interpreter::subrule_needs_no_lr_bookkeeping`]'s cache miss: once per
    /// `(package, rule name)` per token generation, out of line so the probe
    /// that answers every other call stays a few instructions.
    #[inline(never)]
    fn compute_lr_bookkeeping_verdict(
        &mut self,
        name: Symbol,
        pkg: Symbol,
        generation: u64,
    ) -> bool {
        let (decline, code_free) = self.cone_walk(name.as_str(), pkg);
        let verdict = decline.is_none() && code_free;
        super::regex_lr_state::lr_record_skip_verdict(name, pkg, generation, verdict);
        verdict
    }

    /// `true` when every definition answering to `<name>` in `pkg` compiles to
    /// the same rule-call edges on every match attempt.
    ///
    /// A body is re-parsed per call when its text carries an interpolation, and
    /// a `$`-valued `Regex` is spliced in as pattern SOURCE
    /// (`interpolate_bound_regex_scalars`), so such a body really can gain or
    /// lose a call edge between two attempts. But that interpolation pass treats
    /// an embedded `{ ... }` code block as opaque, so a sigil that only appears
    /// inside one — `token part { \w+ { $n++ } }`, the overwhelmingly common
    /// case — does not make the parse value-dependent at all.
    // Cost: O(1) expected once memoized for the token generation; the first
    // call per (pkg, name) resolves the candidates and scans their text, O(t),
    // t = their total length. A grammar's first parse asks it once per
    // subrule call site for every LTM, prefilter and left-call analysis, ~1k
    // times on CSS::Module's CSS3 grammar (#17640).
    pub(super) fn rule_body_edges_are_generation_stable(
        &mut self,
        name: &str,
        pkg: Symbol,
    ) -> bool {
        let generation =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        let key = (pkg, Symbol::intern(name));
        if let Some(hit) = STABLE_EDGES.with(|c| {
            let c = c.borrow();
            (c.0 == generation).then(|| c.1.get(&key).copied()).flatten()
        }) {
            return hit;
        }
        let verdict = self
            .resolve_token_patterns_static_in_pkg(name, pkg)
            .iter()
            .all(|(pattern, _, _, _)| pattern_text_is_static_outside_code_blocks(pattern));
        STABLE_EDGES.with(|c| {
            let mut c = c.borrow_mut();
            if c.0 != generation {
                c.0 = generation;
                c.1.clear();
            }
            c.1.insert(key, verdict);
        });
        verdict
    }
}

thread_local! {
    /// `(pkg, name) -> rule_body_edges_are_generation_stable`'s verdict, keyed
    /// by the token generation like the other call-graph memos (the answer
    /// reads only the registered rule bodies' text).
    #[allow(clippy::type_complexity)]
    static STABLE_EDGES: std::cell::RefCell<(u64, rustc_hash::FxHashMap<(Symbol, Symbol), bool>)> =
        std::cell::RefCell::new((0, rustc_hash::FxHashMap::default()));
}

/// [`Interpreter::rule_body_edges_are_generation_stable`]'s scan: blank out
/// every balanced `{ ... }` code block and ask the ordinary staticness question
/// about what is left. An unbalanced block is answered `false` rather than
/// guessed at.
// Cost: O(t), t = the pattern's length; no copy of one without a `{`.
fn pattern_text_is_static_outside_code_blocks(pattern: &str) -> bool {
    if !pattern.contains('{') {
        return crate::runtime::regex_parse::regex_pattern_is_static(pattern);
    }
    let chars: Vec<char> = pattern.chars().collect();
    let mut blanked = String::with_capacity(pattern.len());
    let mut i = 0usize;
    while i < chars.len() {
        let c = chars[i];
        if c == '\\' {
            blanked.push(c);
            i += 1;
            if i < chars.len() {
                blanked.push(chars[i]);
                i += 1;
            }
            continue;
        }
        if c == '{' {
            let mut depth = 1usize;
            let mut j = i + 1;
            while j < chars.len() && depth > 0 {
                match chars[j] {
                    '\\' => j += 1,
                    '{' => depth += 1,
                    '}' => depth -= 1,
                    _ => {}
                }
                j += 1;
            }
            if depth > 0 {
                return false;
            }
            // Keep the braces so a `**{...}` quantifier still reads as one.
            blanked.push('{');
            blanked.push('}');
            i = j;
            continue;
        }
        blanked.push(c);
        i += 1;
    }
    crate::runtime::regex_parse::regex_pattern_is_static(&blanked)
}

/// Append every rule `pattern` (matched in `pkg`) can dispatch to. Returns
/// `false` when it contains a construct whose target is not statically known,
/// in which case `out` is meaningless.
fn collect_pattern_calls(pattern: &RegexPattern, pkg: Symbol, out: &mut DirectCalls) -> bool {
    pattern.tokens.iter().all(|token| {
        // `** { ... }` decides its repeat count by running the block.
        if matches!(
            token.quant,
            crate::runtime::regex_types::RegexQuant::RepeatCode(_)
        ) {
            out.runs_user_code = true;
        }
        collect_atom_calls(&token.atom, pkg, out)
            && token
                .separator
                .as_ref()
                .is_none_or(|sep| collect_pattern_calls(&sep.pattern, pkg, out))
    })
}

fn collect_atom_calls(atom: &RegexAtom, pkg: Symbol, out: &mut DirectCalls) -> bool {
    match atom {
        // Matches text or asserts on its own; reaches no dispatcher.
        RegexAtom::Literal(_)
        | RegexAtom::LiteralGrapheme(_)
        | RegexAtom::Any
        | RegexAtom::CharClass(_)
        | RegexAtom::Newline
        | RegexAtom::NotNewline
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
        // Interpolates a variable's STRING value as a literal, not as a rule.
        | RegexAtom::VarInterp(_)
        | RegexAtom::VarInterpMarkless(_)
        | RegexAtom::QqInterp { .. }
        | RegexAtom::SameAssertion { .. }
        | RegexAtom::AtPosition(..)
        | RegexAtom::TildeMarker => true,
        // User code. See the module header: it names no edge the walk can
        // record, but it is recorded, because the left-recursion gate refuses
        // a cone that runs it.
        RegexAtom::CodeAssertion { .. } | RegexAtom::VarDecl { .. } => {
            out.runs_user_code = true;
            true
        }
        // `<:Numeric_Value(...)>` takes a predicate expression; the bare
        // property form does not.
        RegexAtom::UnicodeProp { args, .. } => {
            out.runs_user_code |= args.is_some();
            true
        }
        RegexAtom::Group(p) | RegexAtom::CaptureGroup(p) | RegexAtom::CaptureIsolatedGroup(p) | RegexAtom::CaptureIsolatedGroupScoped(p, _) => {
            collect_pattern_calls(p, pkg, out)
        }
        RegexAtom::Alternation(alts)
        | RegexAtom::SequentialAlternation(alts)
        | RegexAtom::Conjunction(alts) => alts
            .iter()
            .all(|alt| collect_pattern_calls(alt, pkg, out)),
        RegexAtom::Lookaround { pattern, .. } => collect_pattern_calls(pattern, pkg, out),
        RegexAtom::GoalMatch { goal, inner, .. } => {
            collect_pattern_calls(goal, pkg, out) && collect_pattern_calls(inner, pkg, out)
        }
        RegexAtom::WsRule => {
            // `<.ws>` dispatches to whatever `ws` the grammar resolves to.
            out.callees.push((pkg, crate::sym!("ws")));
            true
        }
        RegexAtom::Named(name) => {
            let spec = name.spec();
            // `<::(EXPR)>` names its target at runtime, and a rule call with
            // arguments resolves per argument list — neither is a static edge.
            if spec.lookup_name == "::" || !spec.arg_exprs.is_empty() {
                return false;
            }
            // `<!>` never matches and calls no rule.
            if spec.lookup_name == "!" {
                return true;
            }
            // Anything that is not a plain (possibly qualified) rule name is a
            // form this walk does not model — `<$rx>` interpolates a regex whose
            // own calls are not visible here, and a character-class spec that
            // reached this variant is not a dispatch at all. Both answer
            // "unknown" rather than being recorded as an edge to a rule that
            // does not exist.
            if spec.lookup_name.is_empty()
                || !spec
                    .lookup_name
                    .chars()
                    .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | ':'))
            {
                return false;
            }
            out.callees.push((pkg, spec.lookup_sym));
            true
        }
        // `<{ ... }>` matches whatever regex the code returns; `<~~>` re-enters
        // the enclosing rule by construction.
        RegexAtom::ClosureInterpolation { .. }
        | RegexAtom::CodeInterp { .. }
        | RegexAtom::VarAssertion(_)
        | RegexAtom::RecurseSelf(_) => false,
    }
}
