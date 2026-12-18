//! What an LTM NFA build read from the interpreter, so a built NFA can be kept
//! across a token change that does not reach it (#22704), and run for a
//! sibling package whose rules resolve the same way (ADR-22704 D2).
//!
//! An NFA is a function of the pattern it was built from and of the answers
//! the build got for each rule it inlined: is the rule's body stable, which
//! candidates does it resolve to, is an empty resolution a grammar method.
//! The build records each question and answer here, with every package
//! written relative to the package the build was for ([`Rel::Run`] for that
//! package itself). Asking every question again, for the same package or for
//! another one, and getting the same answers means a build would produce the
//! same NFA.
//!
//! Candidates are compared two ways. For the package the NFA was built for,
//! by identity: an unchanged candidate list keeps its `TokenCandidates`
//! (`resolve_parsed_token_candidates_keyed`). For any package, by content:
//! each candidate's pattern text, its packages (relative), its `:sym` key and
//! the questions its parse asked with their answers (ADR-17640's plan inputs:
//! the same text with the same answers parses to the same tree).

use super::super::*;
use super::regex_helpers::NamedRegexLookupSpec;
use super::regex_token_candidates::TokenCandidates;
use crate::regex_syntax::plan_inputs::PlanInputs;
use crate::symbol::Symbol;
use std::cell::RefCell;
use std::sync::{Arc, Weak};

/// A package as an NFA build saw it: the package the build was for, or
/// another one.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum Rel {
    Run,
    Fixed(Symbol),
}

impl Rel {
    // Cost: O(1).
    fn of(pkg: Symbol, root: Symbol) -> Rel {
        if pkg == root { Rel::Run } else { Rel::Fixed(pkg) }
    }

    // Cost: O(1).
    fn at(self, run: Symbol) -> Symbol {
        match self {
            Rel::Run => run,
            Rel::Fixed(pkg) => pkg,
        }
    }
}

/// One candidate as content: pattern text, dispatch and declaration
/// packages, `:sym` key, and the parse's recorded questions.
pub(super) struct CandidateContent {
    text: String,
    sub_pkg: Rel,
    owner_pkg: Rel,
    sym: Option<String>,
    questions: Arc<PlanInputs>,
}

impl PartialEq for CandidateContent {
    // Cost: O(t + q), t = text length, q = recorded questions.
    fn eq(&self, other: &Self) -> bool {
        self.sub_pkg == other.sub_pkg
            && self.owner_pkg == other.owner_pkg
            && self.sym == other.sym
            && self.text == other.text
            && (Arc::ptr_eq(&self.questions, &other.questions)
                || self.questions.questions == other.questions.questions)
    }
}

/// One question an NFA build asked, with the answer it got.
pub(super) enum NfaDep {
    /// `rule_body_edges_are_generation_stable(name, pkg)`.
    BodyStable(String, Rel, bool),
    /// `resolve_parsed_spec_candidates_in_pkg(spec, pkg)`: by identity (Weak:
    /// a proto that calls itself would otherwise keep its own list alive),
    /// and by content when every candidate's content is known.
    Candidates {
        spec: Arc<NamedRegexLookupSpec>,
        pkg: Rel,
        identity: Option<Weak<TokenCandidates>>,
        content: Option<CandidatesContent>,
    },
    /// `user_method_overloads(pkg, name).is_some()`.
    MethodOverload(Rel, String, bool),
}

/// A resolution as content: `None` for no resolution, else its candidates.
type CandidatesContent = Option<Vec<CandidateContent>>;

thread_local! {
    /// The package of the build in progress and its questions so far, `None`
    /// when no build records.
    static RECORDING: RefCell<Option<(Symbol, Vec<NfaDep>)>> = const { RefCell::new(None) };
}

/// Record a question of the build in progress, if one records; `dep` gets
/// the package the build is for, to write packages relative to it.
// Cost: O(1) amortized, plus `dep`.
fn record(dep: impl FnOnce(Symbol) -> NfaDep) {
    RECORDING.with(|r| {
        if let Some((root, deps)) = r.borrow_mut().as_mut() {
            deps.push(dep(*root));
        }
    });
}

/// Record `rule_body_edges_are_generation_stable(name, pkg) == stable`.
// Cost: O(1).
pub(super) fn record_body_stable(name: &str, pkg: Symbol, stable: bool) {
    record(|root| NfaDep::BodyStable(name.to_string(), Rel::of(pkg, root), stable));
}

/// Record that `spec` in `pkg` resolved to `candidates`.
// Cost: O(c), c = the candidates.
pub(super) fn record_candidates(
    spec: &Arc<NamedRegexLookupSpec>,
    pkg: Symbol,
    candidates: Option<&Arc<TokenCandidates>>,
) {
    record(|root| NfaDep::Candidates {
        spec: Arc::clone(spec),
        pkg: Rel::of(pkg, root),
        identity: candidates.map(Arc::downgrade),
        content: candidates_content(candidates, root),
    });
}

/// Record `user_method_overloads(pkg, name).is_some() == overloads`.
// Cost: O(1).
pub(super) fn record_method_overload(pkg: Symbol, name: &str, overloads: bool) {
    record(|root| NfaDep::MethodOverload(Rel::of(pkg, root), name.to_string(), overloads));
}

/// `candidates` as content relative to `root`, or `None` when some
/// candidate's content is not known (no raw text, or a parse without
/// recorded questions).
// Cost: O(c), c = the candidates.
fn candidates_content(
    candidates: Option<&Arc<TokenCandidates>>,
    root: Symbol,
) -> Option<CandidatesContent> {
    let Some(candidates) = candidates else {
        return Some(None);
    };
    let raw = candidates.raw()?;
    if raw.len() != candidates.len() || candidates.dispatch_failed() {
        return None;
    }
    let mut out = Vec::with_capacity(raw.len());
    for ((text, _, _, _), (parsed, sub_pkg, owner_pkg, sym)) in raw.iter().zip(candidates.iter()) {
        let questions = parsed.derived.plan_inputs.get()?;
        if questions.uncacheable {
            return None;
        }
        out.push(CandidateContent {
            text: text.clone(),
            sub_pkg: Rel::of(*sub_pkg, root),
            owner_pkg: Rel::of(*owner_pkg, root),
            sym: sym.clone(),
            questions: Arc::clone(questions),
        });
    }
    Some(Some(out))
}

/// Run `build` for `root`, returning its result and the questions it asked.
/// A build started inside it records its own questions, not into this one.
// Cost: O(1) plus `build`.
pub(super) fn recording<R>(root: Symbol, build: impl FnOnce() -> R) -> (R, Vec<NfaDep>) {
    let outer = RECORDING.with(|r| r.replace(Some((root, Vec::new()))));
    let result = build();
    let deps = RECORDING
        .with(|r| r.replace(outer))
        .map(|(_, deps)| deps)
        .unwrap_or_default();
    (result, deps)
}

impl Interpreter {
    /// Would a build for `run`, of an NFA whose build for `root` asked
    /// `deps`, get the same answers?
    // Cost: O(d) questions, each as cheap as its memo (a hash probe once the
    // candidates are resolved under the current generation), plus O(c) per
    // candidate list compared by content.
    pub(super) fn nfa_deps_hold(&mut self, deps: &[NfaDep], root: Symbol, run: Symbol) -> bool {
        deps.iter().all(|dep| match dep {
            NfaDep::BodyStable(name, pkg, answer) => {
                self.rule_body_edges_are_generation_stable(name, pkg.at(run)) == *answer
            }
            NfaDep::Candidates {
                spec,
                pkg,
                identity,
                content,
            } => {
                let now = self.resolve_parsed_spec_candidates_in_pkg(spec, pkg.at(run));
                let same_object = run == root
                    && match (&now, identity) {
                        (Some(now), Some(then)) => {
                            then.strong_count() > 0
                                && std::ptr::eq(Arc::as_ptr(now), then.as_ptr())
                        }
                        (None, None) => true,
                        _ => false,
                    };
                same_object
                    || content.as_ref().is_some_and(|then| {
                        candidates_content(now.as_ref(), run).as_ref() == Some(then)
                    })
            }
            NfaDep::MethodOverload(pkg, name, answer) => {
                self.types
                    .registry()
                    .user_method_overloads(pkg.at(run).as_str(), name)
                    .is_some()
                    == *answer
            }
        })
    }
}
