//! The default values a candidate's match computed (#23892).
//!
//! A `where` clause or a `subset` type on an omitted parameter is checked
//! against the parameter's default, so choosing a multi candidate evaluates
//! that default. Rakudo binds the candidate with that very value: the default
//! and the clause run once per call. The matcher therefore publishes what it
//! evaluated here, and the bind of the winner takes it.
//!
//! A parameter is identified by its `code` cell, which every clone of the
//! parse node shares.

use super::*;
use crate::ast::host_slot::HostCell;

/// One evaluated default: the parameter's `code` cell and the raw value,
/// before the coercion and container rules of the bind.
pub(crate) struct MatchedDefault {
    param: HostCell,
    value: Value,
}

/// The defaults one match has evaluated so far.
#[derive(Default)]
pub(super) struct MatchDefaults(Vec<MatchedDefault>);

impl MatchDefaults {
    /// The default already evaluated for `pd` by this match.
    // Cost: O(d), d = the defaults this match evaluated.
    pub(super) fn get(&self, pd: &ParamDef) -> Option<Value> {
        let found = self.0.iter().find(|m| m.param.same_cell(&pd.code))?;
        Some(found.value.clone())
    }

    /// Record that `pd`'s default evaluated to `value`.
    // Cost: O(1) amortized.
    pub(super) fn record(&mut self, pd: &ParamDef, value: &Value) {
        self.0.push(MatchedDefault {
            param: pd.code.clone(),
            value: value.clone(),
        });
    }
}

impl Interpreter {
    /// Hand the defaults of a match that succeeded to the candidate's bind.
    /// They replace what an earlier match of the same candidate left behind.
    // Cost: O(d * l), d = the defaults of the match, l = the defaults of
    // candidates matched and not bound; O(1) for a match that evaluated none.
    pub(super) fn publish_match_defaults(&mut self, defaults: MatchDefaults) {
        if defaults.0.is_empty() {
            return;
        }
        let published = &mut self.dispatch.matched_defaults;
        published.retain(|old| !defaults.0.iter().any(|new| new.param.same_cell(&old.param)));
        published.extend(defaults.0);
    }

    /// The default value the match that chose this candidate computed for
    /// `pd`, handed out once. `trusted`: this bind follows that match; any
    /// other bind drops the value and evaluates its own.
    // Cost: O(l), l = the published defaults; O(1) when there are none.
    pub(crate) fn take_matched_default(&mut self, pd: &ParamDef, trusted: bool) -> Option<Value> {
        let published = &mut self.dispatch.matched_defaults;
        if published.is_empty() {
            return None;
        }
        let at = published.iter().position(|m| m.param.same_cell(&pd.code))?;
        let value = published.swap_remove(at).value;
        trusted.then_some(value)
    }

    /// Run `probe`, which only asks which candidates accept some arguments
    /// (`.cando`): no bind follows, so what its matches evaluated is dropped.
    // Cost: O(1) beyond `probe` and dropping what it published.
    pub(crate) fn without_match_defaults<T>(&mut self, probe: impl FnOnce(&mut Self) -> T) -> T {
        let outer = std::mem::take(&mut self.dispatch.matched_defaults);
        let result = probe(self);
        self.dispatch.matched_defaults = outer;
        result
    }
}
