//! What an LTM NFA build read from the interpreter, so a built NFA can be kept
//! across a token change that does not reach it (#22704).
//!
//! A proto's NFA (`TokenCandidates::proto_nfa`) is a function of its
//! candidates and of the answers the build got for each rule it inlined: is
//! the rule's body stable, which candidates does it resolve to, is an empty
//! resolution a grammar method. The build records each question and answer
//! here. When the token generation moves (any grammar anywhere registered a
//! token), the NFA is kept if asking every question again gives the same
//! answer; candidates are compared by identity, which holds because an
//! unchanged candidate list keeps its `TokenCandidates`
//! (`resolve_parsed_token_candidates_keyed`).

use super::super::*;
use super::regex_helpers::NamedRegexLookupSpec;
use super::regex_token_candidates::TokenCandidates;
use crate::symbol::Symbol;
use std::cell::RefCell;
use std::sync::{Arc, Weak};

/// One question an NFA build asked, with the answer it got.
pub(super) enum NfaDep {
    /// `rule_body_edges_are_generation_stable(name, pkg)`.
    BodyStable(String, Symbol, bool),
    /// `resolve_parsed_spec_candidates_in_pkg(spec, pkg)`, by identity. Weak:
    /// a proto that calls itself would otherwise keep its own list alive.
    Candidates(Arc<NamedRegexLookupSpec>, Symbol, Option<Weak<TokenCandidates>>),
    /// `user_method_overloads(pkg, name).is_some()`.
    MethodOverload(Symbol, String, bool),
}

thread_local! {
    /// The questions of the build in progress, `None` when no build records.
    static RECORDING: RefCell<Option<Vec<NfaDep>>> = const { RefCell::new(None) };
}

/// Record `dep` for the build in progress, if one records.
// Cost: O(1) amortized.
pub(super) fn record(dep: NfaDep) {
    RECORDING.with(|r| {
        if let Some(deps) = r.borrow_mut().as_mut() {
            deps.push(dep);
        }
    });
}

/// Run `build`, returning its result and the questions it asked. A build
/// started inside it records its own questions, not into this one.
// Cost: O(1) plus `build`.
pub(super) fn recording<R>(build: impl FnOnce() -> R) -> (R, Vec<NfaDep>) {
    let outer = RECORDING.with(|r| r.replace(Some(Vec::new())));
    let result = build();
    let deps = RECORDING.with(|r| r.replace(outer)).unwrap_or_default();
    (result, deps)
}

impl Interpreter {
    /// Does every question in `deps` get the same answer now?
    // Cost: O(d) questions, each as cheap as its memo (a hash probe once the
    // candidates are resolved under the current generation).
    pub(super) fn nfa_deps_hold(&mut self, deps: &[NfaDep]) -> bool {
        deps.iter().all(|dep| match dep {
            NfaDep::BodyStable(name, pkg, answer) => {
                self.rule_body_edges_are_generation_stable(name, *pkg) == *answer
            }
            NfaDep::Candidates(spec, pkg, answer) => {
                let now = self.resolve_parsed_spec_candidates_in_pkg(spec, *pkg);
                match (&now, answer) {
                    (Some(now), Some(then)) => {
                        then.strong_count() > 0 && std::ptr::eq(Arc::as_ptr(now), then.as_ptr())
                    }
                    (None, None) => true,
                    _ => false,
                }
            }
            NfaDep::MethodOverload(pkg, name, answer) => {
                self.types
                    .registry()
                    .user_method_overloads(pkg.as_str(), name)
                    .is_some()
                    == *answer
            }
        })
    }
}
