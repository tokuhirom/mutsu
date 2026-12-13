//! Replaying a parse's recorded questions ([`PlanInputs`]) against the
//! package a plan is offered to (ADR-17640 §2.1), and the reads the token
//! class fold's question is made of.
//!
//! The questions are asked again through the same [`RegexParser`] methods
//! that recorded them, so a recorded answer and a replayed one cannot drift.

use super::regex_parser::RegexParser;
use crate::regex_syntax::host::StaticTokenPattern;
use crate::regex_syntax::plan_inputs::{PlanInputs, PlanQuestion};

impl RegexParser<'_> {
    /// The current package and the static candidates of token `name` there,
    /// as the class fold reads them; `None` with no package or no candidate.
    // Cost: O(c), c = the candidates' total pattern length.
    pub(super) fn token_class_fold_candidates(
        &self,
        name: &str,
    ) -> Option<(String, Vec<StaticTokenPattern>)> {
        let rt = self.rt_recorded()?;
        let pkg = rt.current_package();
        if pkg.is_empty() {
            return None;
        }
        let candidates =
            rt.resolve_token_patterns_static_in_pkg(name, crate::symbol::Symbol::intern(&pkg));
        (!candidates.is_empty()).then_some((pkg, candidates))
    }

    /// Whether asking each of `inputs`' questions again, under this parser's
    /// host and its current package, gives the recorded answer. An
    /// uncacheable log never holds. Asked outside any recording parse, so the
    /// replay records nothing.
    // Cost: O(q * t), q = recorded questions, t = one question's table probes
    // (a class fold question re-reads its candidates: O(c) as above).
    pub(crate) fn plan_inputs_still_hold(&self, inputs: &PlanInputs) -> bool {
        !inputs.uncacheable
            && inputs.questions.iter().all(|q| match q {
                PlanQuestion::DefinesToken(name, answer) => {
                    self.grammar_defines_token(name) == *answer
                }
                PlanQuestion::DefinesTokenOrProto(name, answer) => {
                    self.grammar_defines_token_or_proto(name) == *answer
                }
                PlanQuestion::OverridesBuiltin(name, answer) => {
                    self.grammar_overrides_builtin(name) == *answer
                }
                PlanQuestion::TokenClassFold(name, digest) => {
                    self.token_class_fold_candidates(name)
                        .map(|(_, c)| class_fold_digest(&c))
                        == *digest
                }
            })
    }
}

/// A digest of the candidates a class fold read: each one's pattern text,
/// declaring package, owner and symbol, in order. Hashed by text, not by
/// interned id, so it is the same in every process of one binary.
// Cost: O(c), c = the candidates' total length.
pub(super) fn class_fold_digest(candidates: &[StaticTokenPattern]) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut h = std::collections::hash_map::DefaultHasher::new();
    for (pat, pkg, owner, sym) in candidates {
        pat.hash(&mut h);
        pkg.as_str().hash(&mut h);
        owner.as_str().hash(&mut h);
        sym.hash(&mut h);
    }
    h.finish()
}
