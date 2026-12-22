//! A multi method whose only value-dependent parameters are integer
//! comparisons: `UInt`, a `subset` of one comparison, an `Int` literal
//! (#23114).
//!
//! Such a family's winner is a function of the argument type keys plus the
//! outcome of each of those comparisons. So the outcomes, computed up front
//! without running any code, extend the key of `multi_resolve_cache`, and a
//! call plan for the winner is held under the same outcomes
//! (`vm_method_call_plan_where`).
//!
//! Checking them all, not only the ones the ranking would reach, is not
//! observable: a comparison of a plain `Int` with an `Int` literal runs no
//! user code while no user infix operator is declared.

use super::*;
use crate::ast::ParamDef;
use crate::predicate_shape::{IntCompareOp, TopicIntCompare};
use crate::runtime::where_plan_cache::{GuardStep, WhereGuard};
use crate::symbol::Symbol;
use std::sync::Arc;

/// One comparison some candidate makes on its positional argument `pos`.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct IntCheck {
    /// Index among the positional arguments.
    pos: usize,
    cmp: TopicIntCompare,
    /// The type the argument must match for the comparison to be reached.
    base: String,
}

/// The comparisons of one `(class, method)` family.
pub(crate) type IntChecks = Arc<[IntCheck]>;

/// The `pos`-th positional argument of `args`; a named argument is skipped.
// Cost: O(a), a = arguments.
fn positional(args: &[Value], pos: usize) -> Option<&Value> {
    args.iter()
        .filter(|arg| !arg.unwrap_varref().is_string_pair_value())
        .nth(pos)
}

/// `value <cmp>`, for a plain `Int` value while no user infix operator is
/// declared; `None` leaves the answer to the full match.
// Cost: O(1).
fn compare(cmp: TopicIntCompare, value: &Value) -> Option<bool> {
    let ValueView::Int(n) = value.view() else {
        return None;
    };
    if crate::vm::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) != 0 {
        return None;
    }
    Some(match cmp.op {
        IntCompareOp::Lt => n < cmp.rhs,
        IntCompareOp::Le => n <= cmp.rhs,
        IntCompareOp::Gt => n > cmp.rhs,
        IntCompareOp::Ge => n >= cmp.rhs,
        IntCompareOp::Eq => n == cmp.rhs,
    })
}

impl IntCheck {
    /// The outcome for this call's arguments, or `None` when it is not one
    /// comparison of a plain `Int`.
    // Cost: O(a), a = arguments.
    pub(crate) fn answer(&self, args: &[Value]) -> Option<bool> {
        compare(self.cmp, positional(args, self.pos)?)
    }
}

impl Interpreter {
    /// The comparisons of `(class, method)`, when it is a multi whose match
    /// is otherwise a function of the argument type keys. Memoized.
    // Cost: O(1) amortized; a miss is O(m * c * p), m = MRO length, c =
    // candidates per class, p = parameters.
    fn method_int_checks(&mut self, class_sym: Symbol, method_sym: Symbol) -> Option<IntChecks> {
        // A unit's own `subset UInt` / `subset Int` makes the core names mean
        // something else in that unit only.
        if self.types.core_scalar_name_subset {
            return None;
        }
        let key = (class_sym, method_sym);
        if let Some(known) = self.caches.method_int_checks.get(&key) {
            return known.clone();
        }
        let checks = self.collect_method_int_checks(class_sym, method_sym);
        self.caches.method_int_checks.insert(key, checks.clone());
        checks
    }

    // Cost: O(m * c * p), as `method_int_checks`'s miss.
    fn collect_method_int_checks(
        &mut self,
        class_sym: Symbol,
        method_sym: Symbol,
    ) -> Option<IntChecks> {
        let mut any_multi = false;
        let mut checks: Vec<IntCheck> = Vec::new();
        for owner in self.types.class_mro(class_sym.as_str()).iter() {
            let Some(overloads) = self
                .types
                .registry()
                .get_method_overloads_with_role_fallback(owner.as_str(), method_sym.as_str())
            else {
                continue;
            };
            for def in &overloads {
                any_multi |= def.is_multi;
                let mut pos = 0;
                for pd in def.param_defs.iter() {
                    if self.method_param_reads_value(pd) {
                        if pd.is_invocant || pd.named || pd.is_variadic() {
                            return None;
                        }
                        let check = self.param_int_check(pd, pos)?;
                        if !checks.contains(&check) {
                            checks.push(check);
                        }
                    }
                    if !pd.is_invocant && !pd.named {
                        pos += 1;
                    }
                }
            }
        }
        (any_multi && !checks.is_empty()).then(|| checks.into())
    }

    /// The comparison `pd` makes, when that is all of its match the argument
    /// type key does not decide.
    // Cost: O(1) plus the type-name lookups.
    fn param_int_check(&mut self, pd: &ParamDef, pos: usize) -> Option<IntCheck> {
        if self.literal_only_reads_value(pd) {
            let literal = pd.literal_value.as_ref()?;
            let crate::ast::LitView::Int(rhs) = literal.view() else {
                return None;
            };
            return Some(IntCheck {
                pos,
                cmp: TopicIntCompare {
                    op: IntCompareOp::Eq,
                    rhs,
                },
                base: pd.type_constraint.clone().unwrap_or_else(|| "Mu".to_string()),
            });
        }
        if !self.subset_only_reads_value(pd) {
            return None;
        }
        let (name, _) = crate::runtime::types::strip_type_smiley(pd.type_constraint.as_deref()?);
        let (base, cmp) = self.int_compare_subset(name)?;
        Some(IntCheck { pos, cmp, base })
    }

    /// The family's comparisons that apply to these arguments, with their
    /// outcomes: a function of the argument type keys, but for the outcomes.
    /// `None` when the family is not one of comparisons, or an argument
    /// needs the full match (a big `Int`, an enum value).
    // Cost: O(k * a), k = the family's comparisons, a = arguments, plus one
    // type check per comparison whose argument is not a plain `Int`.
    fn int_check_outcomes(
        &mut self,
        class_sym: Symbol,
        method_sym: Symbol,
        args: &[Value],
    ) -> Option<Vec<(IntCheck, bool)>> {
        let checks = self.method_int_checks(class_sym, method_sym)?;
        let mut outcomes = Vec::with_capacity(checks.len());
        for check in checks.iter() {
            // A candidate the call has no argument for: the key's arity
            // decides it.
            let Some(arg) = positional(args, check.pos) else {
                continue;
            };
            match compare(check.cmp, arg) {
                Some(held) => outcomes.push((check.clone(), held)),
                None if matches!(arg.view(), ValueView::Int(_)) => return None,
                None => {
                    let arg = crate::runtime::types::unwrap_varref_value_for_dispatch(arg)
                        .with_deref(Value::clone);
                    if self.type_matches_value(&check.base, &arg) {
                        return None;
                    }
                }
            }
        }
        Some(outcomes)
    }

    /// Extend `keys`, the argument type keys of a call of `class.method`,
    /// with the outcomes its family's comparisons have, so that they decide
    /// the winner. `false` when they do not.
    // Cost: as `int_check_outcomes`.
    pub(crate) fn push_int_check_outcomes(
        &mut self,
        class_sym: Symbol,
        method_sym: Symbol,
        args: &[Value],
        keys: &mut Vec<Symbol>,
    ) -> bool {
        let Some(outcomes) = self.int_check_outcomes(class_sym, method_sym, args) else {
            return false;
        };
        // Which comparisons apply is a function of the type keys, so the
        // outcomes alone, in order, tell two calls apart.
        keys.extend(outcomes.iter().map(|&(_, held)| outcome_key(held)));
        true
    }

    /// The guard a call plan for the winner of this call may be replayed
    /// under.
    // Cost: as `int_check_outcomes`.
    pub(crate) fn int_check_guard(
        &mut self,
        class_sym: Symbol,
        method_sym: Symbol,
        args: &[Value],
    ) -> Option<WhereGuard> {
        let outcomes = self.int_check_outcomes(class_sym, method_sym, args)?;
        Some(
            outcomes
                .into_iter()
                .map(|(check, held)| (GuardStep::Int(check), held))
                .collect(),
        )
    }
}

/// The key of one outcome. A NUL cannot occur in a type name, so it never
/// reads as the key of an argument.
// Cost: O(1).
fn outcome_key(held: bool) -> Symbol {
    static KEYS: std::sync::OnceLock<[Symbol; 2]> = std::sync::OnceLock::new();
    KEYS.get_or_init(|| ["\u{0}check-failed", "\u{0}check-held"].map(Symbol::intern))
        [usize::from(held)]
}
