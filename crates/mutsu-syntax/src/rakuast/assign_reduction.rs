//! `[+=] $a, $b, $c`: a reduction with an assignment, which writes the
//! containers it folds (#24575).
//!
//! Measured against rakudo 2026.11: `[=] $a, $b, $c` assigns from the right
//! (`$a = ($b = $c)`), a compound assignment from the left
//! (`($a += $b) += $c`), and `R` swaps the operands of each step. The parser
//! and the lowering of a `Term::Reduce` both build the assignments, so that
//! every pass over the tree sees what is written; the reduction itself is kept
//! as [`Spelling::AssignReduction`].

use super::compound::lower::{
    lower_compound_expression, written_compound_assignment, written_routine_compound_assignment,
    written_set_assignment,
};
use super::compound::op::compound_assign_op_from_name;
use super::compound::set::set_op_from_spelling;
use super::infix_spelling::plain_infix;
use super::lower::{named_child_or_positional, positional_leaf};
use super::view::node_field;
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parsed::{Assign, CompoundMeta, ParsedExpr};
use crate::ast::spelled::Spelling;
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{VisitMut, walk_expr_mut};
use crate::parser::PError;
use crate::rakuast::ItemView;
use crate::token_kind::TokenKind;

/// The assignment a reduction's operator is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct AssignInfix<'a> {
    /// Written with an `R` in front.
    pub(crate) reversed: bool,
    /// The infix in front of the `=`; empty for the plain `=`.
    pub(crate) base: &'a str,
}

/// Reads `op` (`+=`, `=`, `R+=`), without the `\` of a triangle reduction.
/// `None` for an operator that assigns nothing (`==`, `<=`, `!=`).
// Cost: O(n), n = length of `op`.
pub(crate) fn read(op: &str) -> Option<AssignInfix<'_>> {
    let (reversed, infix) = match op.strip_prefix('R') {
        Some(infix) => (true, infix),
        None => (false, op),
    };
    let base = infix.strip_suffix('=')?;
    // `Z!==` and `R<=` compare, as the `==` and `<=` in them do.
    let compared = infix.trim_start_matches(['R', 'X', 'Z', '!']);
    let is_core = [infix, compared].iter().any(|name| {
        *name != "="
            && crate::core_infix_names::longest_core_symbolic_infix(name)
                .is_some_and(|core| core.len() == name.len())
    });
    (base.is_empty() || !is_core).then_some(AssignInfix { reversed, base })
}

impl AssignInfix<'_> {
    /// The infix node: `MetaInfix::Assign(Infix("+"))`, or `Assignment(:item)`
    /// for `=`, inside a `MetaInfix::Reverse` for an `R`.
    // Cost: O(n), n = length of the infix.
    pub(super) fn node(self) -> RakuAstNode {
        let assignment = match self.base {
            "" => RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::Assignment,
                fields: vec![RakuAstField {
                    name: None,
                    value: RakuAstFieldValue::Adverb("item"),
                }],
            },
            base => RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::MetaInfixAssign,
                fields: vec![node_field(None, plain_infix(base))],
            },
        };
        if !self.reversed {
            return assignment;
        }
        RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::MetaInfixReverse,
            fields: vec![node_field(None, assignment)],
        }
    }
}

/// The infix node of the compound assignment `op`: `+=`, `R-=`, or `R==` for
/// `$x R= $y`.
// Cost: O(n), n = length of `op`.
pub(super) fn assignment_infix(op: &str) -> RakuAstNode {
    let base = op.strip_suffix('=').unwrap_or(op);
    let infix = match base.strip_prefix('R') {
        Some("=") => AssignInfix {
            reversed: true,
            base: "",
        },
        Some(inner) if !inner.is_empty() => AssignInfix {
            reversed: true,
            base: inner,
        },
        _ => AssignInfix {
            reversed: false,
            base,
        },
    };
    infix.node()
}

/// The operator an assignment's infix node spells (`+=`, `=`), whether or not
/// brackets are around it; `None` for any other node.
// Cost: O(d), d = depth of the brackets.
pub(super) fn operator_of(infix: &RakuAstNode) -> Option<String> {
    let inner = || named_child_or_positional(infix).ok();
    match infix.class {
        RakuAstClass::Assignment => Some("=".to_string()),
        RakuAstClass::BracketedInfix => operator_of(inner()?),
        RakuAstClass::MetaInfixAssign => {
            let mut base = inner()?;
            while base.class == RakuAstClass::BracketedInfix {
                base = named_child_or_positional(base).ok()?;
            }
            match positional_leaf(base).ok()?.view() {
                ItemView::Str(op) if base.class == RakuAstClass::Infix => Some(format!("{op}=")),
                _ => None,
            }
        }
        _ => None,
    }
}

/// One step of the reduction: `target OP= source`.
// Cost: O(n), n = size of both.
fn step(infix: AssignInfix<'_>, target: Expr, source: Expr) -> Result<Expr, PError> {
    let (target, source) = match infix.reversed {
        true => (source, target),
        false => (target, source),
    };
    if infix.base.is_empty() {
        let node = Assign::written(target, source);
        return Ok(Expr::Ast(Box::new(ParsedExpr::Assign(node))));
    }
    if let Some(op) = compound_assign_op_from_name(infix.base) {
        return written_compound_assignment(target, op, CompoundMeta::Plain, source);
    }
    if set_op_from_spelling(infix.base).is_some() {
        return Ok(written_set_assignment(target, infix.base, source));
    }
    written_routine_compound_assignment(target, infix.base.to_string(), source)
}

/// The assignments `[op] items` runs. `None` when their number is not known
/// before the program runs (`[+=] |@a`) or when there is nothing to assign to.
// Cost: O(k·n), k = items, n = their size.
fn assignments(infix: AssignInfix<'_>, items: &[Expr]) -> Result<Option<Expr>, PError> {
    let slips = |item: &Expr| {
        matches!(
            item,
            Expr::Unary {
                op: TokenKind::Pipe,
                ..
            }
        )
    };
    let [first, middle @ .., last] = items else {
        return Ok(None);
    };
    if items.iter().any(slips) {
        return Ok(None);
    }
    let grouped = |expr| Expr::Grouped(Box::new(expr));
    if infix.base.is_empty() && !infix.reversed {
        let mut value = last.clone();
        for target in middle.iter().rev() {
            value = grouped(step(infix, target.clone(), value)?);
        }
        return step(infix, first.clone(), value).map(Some);
    }
    // `$a += $b; $a += $c`: what names its container twice alike is not
    // evaluated twice by it.
    if let (false, Expr::Var(_)) = (infix.reversed, first) {
        let steps = items[1..]
            .iter()
            .map(|item| step(infix, first.clone(), item.clone()).map(Stmt::Expr))
            .collect::<Result<Vec<_>, _>>()?;
        return Ok(Some(match middle {
            [] => step(infix, first.clone(), last.clone())?,
            _ => Expr::desugar_block(steps),
        }));
    }
    let mut folded = first.clone();
    for item in middle {
        folded = grouped(step(infix, folded, item.clone())?);
    }
    step(infix, folded, last.clone()).map(Some)
}

/// `[op] list` for an operator [`read`] knows, `op` with the `\` of a triangle
/// reduction. Where the assignments cannot be written out, the routine of the
/// operator folds the list.
// Cost: O(k·n), k = items of the list, n = their size.
pub(crate) fn build(op: &str, list: Expr) -> Result<Expr, PError> {
    let (scan, name) = match op.strip_prefix('\\') {
        Some(name) => ("\\", name),
        None => ("", op),
    };
    let reduction = |op: String, list: Expr| Expr::Reduction {
        op,
        expr: Box::new(list),
    };
    let Some(infix) = read(name) else {
        return Ok(reduction(op.to_string(), list));
    };
    let run = match &list {
        // What the compound assignment cannot store into, the routine is told of.
        Expr::ArrayLiteral(items) if scan.is_empty() => assignments(infix, items).unwrap_or(None),
        _ => None,
    };
    let run = match run {
        Some(run) => run,
        None if infix.base.is_empty() => return Ok(reduction(op.to_string(), list)),
        None => {
            // A term of its own, since no declaration names the routine.
            let routine = Expr::Grouped(Box::new(Expr::CodeVar(format!("infix:<{name}>"))));
            let (routine, list) = super::function_meta::named_routine(routine, list.clone());
            reduction(format!("{scan}&{routine}"), list)
        }
    };
    Ok(Expr::spelled(run, || {
        Spelling::AssignReduction(Box::new(reduction(op.to_string(), list)))
    }))
}

/// [`build`] for a tree that no parser pass goes over any more: the
/// assignments are converted here.
// Cost: O(k·n), k = items of the list, n = their size.
pub(super) fn lower(op: &str, list: Expr) -> Result<Expr, PError> {
    let mut built = build(op, list)?;
    let mut convert = Convert { failed: None };
    convert.visit_expr_mut(&mut built);
    match convert.failed {
        Some(error) => Err(error),
        None => Ok(built),
    }
}

/// Converts the assignments kept in their RakuAST shape, innermost first.
struct Convert {
    failed: Option<PError>,
}

impl VisitMut for Convert {
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        walk_expr_mut(self, expr);
        let Expr::Ast(node) = expr else { return };
        if !matches!(
            node.as_ref(),
            ParsedExpr::Assign(_) | ParsedExpr::CompoundAssign(_)
        ) {
            return;
        }
        let Expr::Ast(node) = std::mem::replace(expr, Expr::Whatever) else {
            return;
        };
        match *node {
            ParsedExpr::Assign(assign) => *expr = super::lower_expression_assign(assign),
            ParsedExpr::CompoundAssign(compound) => match lower_compound_expression(compound) {
                Ok(lowered) => *expr = lowered,
                Err(error) => self.failed = Some(error),
            },
            _ => {}
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_assignment_is_told_from_a_comparison() {
        let base = |op| read(op).map(|infix| (infix.reversed, infix.base.to_string()));
        assert_eq!(base("+="), Some((false, "+".to_string())));
        assert_eq!(base("R="), Some((true, String::new())));
        assert_eq!(base("min="), Some((false, "min".to_string())));
        for op in [
            "==", "<=", ">=", "!=", "===", "+", "R==", "!==", "Z!==", "X<=", "RZ==",
        ] {
            assert_eq!(base(op), None, "{op}");
        }
    }
}
