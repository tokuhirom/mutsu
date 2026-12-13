//! The `Routine.prec` of a routine whose name is not an operator's (#21405).

use crate::ast::Expr;
use crate::value::Value;

/// The `Routine.prec` hash the traits of a routine whose name is not an
/// operator's (`my sub op($a, $b) is equiv(&infix:<~>)`, an anonymous `sub`)
/// declare, as rakudo records it on any routine (#21405): the target's
/// `prec`/`dba` (marked for `tighter`/`looser`), and an `assoc` only when `is
/// assoc` gives one -- a plain routine has no operator category to default it
/// from. Not registered for the scope: the name denotes no operator, and a
/// later binding under an operator name (`sub EXPORT`'s `'&infix:<zz>' =>
/// &op`) reads it from the routine (ADR-17558 §2.2).
// Cost: O(k) plus the operator-table lookup of the target, k = entry count.
pub(super) fn plain_routine_prec(
    associativity: Option<&str>,
    precedence_trait: Option<&(String, String)>,
) -> Option<crate::op_prec::OpPrec> {
    use crate::op_prec::{OpPrec, for_name, trait_target_name};
    let assoc = associativity.filter(|a| !matches!(*a, "equiv" | "tighter" | "looser"));
    let prec = match precedence_trait {
        Some((relation, target)) => {
            let target = trait_target_name(target);
            let base = super::super::simple::lookup_op_prec(&target)
                .or_else(|| for_name(&target).map(OpPrec::from_entries))?;
            OpPrec::relative_to(relation, base).without("assoc")
        }
        None => OpPrec::from_entries(&[]),
    };
    match assoc {
        Some(assoc) => Some(prec.with_assoc(assoc)),
        None if precedence_trait.is_none() => None,
        None => Some(prec),
    }
}

/// The `__prec` trait an anonymous routine (`sub ($a, $b) is equiv(&infix:<~>)
/// { }`) carries for its `is equiv/tighter/looser` / `is assoc` traits, or
/// `None` when it has none (#21405). The parser and the RakuAST lowering
/// share it, as they share [`super::op_prec_trait`].
// Cost: as [`plain_routine_prec`].
pub(crate) fn anon_routine_prec_trait(
    associativity: Option<&str>,
    precedence_trait: Option<&(String, String)>,
) -> Option<(String, Option<Expr>)> {
    let prec = plain_routine_prec(associativity, precedence_trait)?;
    Some((
        "__prec".to_string(),
        Some(Expr::Literal(crate::ast::Literal::from(Value::str(
            prec.encode(),
        )))),
    ))
}
