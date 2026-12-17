//! Written delimiters of attribute trait arguments.

use super::super::lower::{lower_expr, named_child, named_child_or_positional};
use super::super::view::{node_field, statement_expression, view_expr};
use super::super::{RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, spelled::Spelling};
use crate::scope::NameScope;
use crate::value::ValueView;

pub(super) fn trait_argument(
    names: &NameScope,
    argument: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    match argument {
        Expr::Spelled(spelled) if matches!(spelled.spelling, Spelling::BracketTraitArgument) => {
            view_expr(names, &spelled.expr)
        }
        Expr::Grouped(inner) if matches!(**inner, Expr::ArrayLiteral(_)) => {
            paren_argument(names, inner)
        }
        other => paren_argument(names, other),
    }
}

/// `(EXPR)` as a trait argument.
// Cost: O(e), e = size of the expression.
pub(in crate::rakuast) fn paren_argument(
    names: &NameScope,
    expr: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    let semilist = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::SemiList,
        fields: vec![node_field(
            None,
            statement_expression(view_expr(names, expr)?),
        )],
    };
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::CircumfixParentheses,
        fields: vec![node_field(None, semilist)],
    })
}

/// The expression inside a `(EXPR)` trait argument.
// Cost: O(e), e = size of the expression.
pub(in crate::rakuast) fn lower_paren_argument(
    names: &NameScope,
    owner: &RakuAstNode,
    argument: &RakuAstNode,
) -> Result<Expr, ParseFailure> {
    let refuse = || super::super::lower::unsupported(owner);
    if argument.class != RakuAstClass::CircumfixParentheses {
        return Err(refuse());
    }
    let semilist = named_child_or_positional(argument)?;
    let [statement] = semilist.fields.as_slice() else {
        return Err(refuse());
    };
    let RakuAstFieldValue::Node(statement) = &statement.value else {
        return Err(refuse());
    };
    let ValueView::RakuAst(statement) = statement.view() else {
        return Err(refuse());
    };
    if statement.class != RakuAstClass::StatementExpression || statement.fields.len() != 1 {
        return Err(refuse());
    }
    lower_expr(names, named_child(statement, "expression")?)
}
