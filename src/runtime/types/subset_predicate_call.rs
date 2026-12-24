//! Calling a subset's `where` predicate as a closure, and the fallible type
//! check that lets an exception thrown by such a predicate escape.

use super::*;

impl Interpreter {
    /// Run a callable subset predicate on `arg` and report whether it accepts
    /// it. A predicate that throws (`die`, or `fail` in its block body, which
    /// is no routine to return a `Failure` from) rejects the value and records
    /// the exception in `why`; the fallible checks
    /// ([`Self::type_matches_value_checked`]) raise it, as rakudo lets it
    /// propagate out of every type check. A returned `Failure` is just a false
    /// verdict, as `Failure.Bool` is in rakudo.
    // Cost: O(1) plus the predicate's own body.
    pub(super) fn call_subset_predicate(
        &mut self,
        callable: Value,
        arg: Value,
        why: &mut Option<Box<RuntimeError>>,
    ) -> bool {
        let compiled =
            matches!(callable.view(), ValueView::Sub(ref data) if data.compiled_code.is_some());
        let called = if compiled {
            // The value under test has no container for the block's `$_`.
            let site = crate::vm::TopicArgSite {
                bare: true,
                ..Default::default()
            };
            self.vm_call_on_value_at(callable, vec![arg], None, site)
        } else {
            self.call_sub_value(callable, vec![arg])
        };
        match called.and_then(|v| self.eval_truthy_result(&v)) {
            Ok(truth) => truth,
            Err(e) => {
                super::type_matching::record_subset_where_fail(why, e);
                false
            }
        }
    }

    /// [`Self::type_matches_value`], raising the exception a subset's `where`
    /// predicate threw instead of reading it as a mismatch. Rakudo propagates
    /// such an exception out of parameter binding, multi dispatch, smartmatch
    /// and assignment alike (`my subset S where { die "x" }; 1 ~~ S` dies with
    /// `x`), so those funnels check through this.
    // Cost: as `type_matches_value`.
    pub(crate) fn type_matches_value_checked(
        &mut self,
        constraint: &str,
        value: &Value,
    ) -> Result<bool, RuntimeError> {
        self.type_matches_value_checked_for(constraint, None, value)
    }

    /// [`Self::type_matches_value_checked`] for a caller that may already
    /// hold `constraint`'s symbol.
    // Cost: as `type_matches_value_checked`.
    pub(crate) fn type_matches_value_checked_for(
        &mut self,
        constraint: &str,
        constraint_sym: Option<crate::symbol::Symbol>,
        value: &Value,
    ) -> Result<bool, RuntimeError> {
        let mut why = None;
        let matched = self.type_matches_value_why_for(constraint, constraint_sym, value, &mut why);
        match why {
            Some(e) if !matched => Err(*e),
            _ => Ok(matched),
        }
    }
}
