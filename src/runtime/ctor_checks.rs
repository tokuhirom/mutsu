//! What an object under construction has had checked.
//!
//! A `where` clause, of an attribute or of the `subset` it is declared with,
//! is the program's code: rakudo runs it once for each value an attribute is
//! given. A construction looks at its attributes in several phases (the named
//! arguments, the initializers, after `BUILD`, after `TWEAK`), and a store in
//! a phase checks its value by itself. So each acceptance is noted here, and a
//! phase passes over the value a clause accepted before.

use super::*;
use crate::symbol::Symbol;
use crate::value::identity::values_identical;

/// The checks that passed while an object is built.
#[derive(Default)]
pub(crate) struct CtorChecks(Vec<Accepted>);

struct Accepted {
    /// The address of the clause's shared code.
    clause: usize,
    value: Value,
    /// The attribute the check stands for, once a phase looked it up: another
    /// one of the same type and value has a check of its own.
    attribute: Option<Symbol>,
}

impl Interpreter {
    /// Run `build`, the construction of one object, with nothing checked yet.
    // Cost: O(1) plus `build`.
    pub(crate) fn constructing<R>(&mut self, build: impl FnOnce(&mut Self) -> R) -> R {
        let outer = self.types.ctor_checks.replace(CtorChecks::default());
        let built = build(self);
        self.types.ctor_checks = outer;
        built
    }

    /// Note that `clause` accepted `value`, when an object is being built.
    // Cost: O(1) amortized.
    pub(crate) fn note_clause_accepted(&mut self, clause: Option<usize>, value: &Value) {
        if let Some(checks) = &mut self.types.ctor_checks
            && let Some(clause) = clause
        {
            checks.0.push(Accepted { clause, value: value.clone(), attribute: None });
        }
    }

    /// Whether `clause` accepted `value` for `attribute` in the construction in
    /// progress.
    // Cost: O(c) value comparisons, c = the checks noted.
    pub(super) fn clause_accepted(
        &mut self,
        clause: Option<usize>,
        attribute: Symbol,
        value: &Value,
    ) -> bool {
        let (Some(checks), Some(clause)) = (&mut self.types.ctor_checks, clause) else {
            return false;
        };
        let passed = checks.0.iter_mut().find(|check| {
            check.clause == clause
                && check.attribute.is_none_or(|by| by == attribute)
                && values_identical(&check.value, value)
        });
        passed.is_some_and(|check| {
            check.attribute = Some(attribute);
            true
        })
    }

    /// Note that the check by `clause` that just passed was the one of
    /// `attribute`.
    // Cost: O(1).
    pub(super) fn claim_last_check(&mut self, clause: Option<usize>, attribute: Symbol) {
        if let Some(last) = self.types.ctor_checks.as_mut().and_then(|checks| checks.0.last_mut())
            && last.attribute.is_none()
            && Some(last.clause) == clause
        {
            last.attribute = Some(attribute);
        }
    }

    /// The `subset` that an attribute's `constraint` names, as a clause.
    // Cost: O(1) expected.
    pub(super) fn subset_clause(&self, constraint: &str) -> Option<usize> {
        self.types.registry().subsets.get(constraint).map(subset_address)
    }
}

/// `subset` as a clause.
// Cost: O(1).
pub(super) fn subset_address(subset: &std::sync::Arc<SubsetDef>) -> usize {
    std::sync::Arc::as_ptr(subset) as usize
}

/// The `where` clause `pred` of an attribute; `None` for one that runs no code
/// of the program.
// Cost: O(1).
pub(super) fn clause_address(pred: &crate::opcode::DeclTraitArg) -> Option<usize> {
    match pred {
        crate::opcode::DeclTraitArg::Compiled(code) => {
            Some(std::sync::Arc::as_ptr(&code.code) as usize)
        }
        _ => None,
    }
}
