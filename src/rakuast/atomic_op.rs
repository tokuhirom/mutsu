//! The atomic operators in RakuAST, measured on rakudo 2026.09.
//!
//! `⚛$x` is `ApplyPrefix(Prefix "⚛", Var::Lexical)`, `$x ⚛= 5` an
//! `ApplyInfix(Infix "⚛=")`, `$x⚛++` an `ApplyPostfix(Postfix operator =>
//! "⚛++")`, `++⚛$x` a prefix `"++⚛"` and `$x ⚛+= 2` an infix `"⚛+="`: plain
//! operator nodes, the atomicity being in the operator's name. The parser's
//! spelling of each is `ast::atomic_op`'s.

use super::lower::{leaf_str, lower_expr, named_child, positional_leaf};
use super::view::{leaf_field, node_field, plain_infix, postfix_operand, view_expr};
use super::{RakuAstClass, RakuAstNode};
use crate::ast::atomic_op::{self, Atomic, Category};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::parsed::AtomicVar;
use crate::ast::{Expr, temporize};
use crate::scope::NameScope;
use crate::value::{Value, ValueView};

fn prefix_op(operator: &str) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::Prefix,
        fields: vec![leaf_field(None, Value::str(operator.to_string()))],
    }
}

fn postfix_op(operator: &str) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::Postfix,
        fields: vec![leaf_field(
            Some("operator"),
            Value::str(operator.to_string()),
        )],
    }
}

/// The node of `⚛$x` / `$x ⚛= VALUE`, the parser's [`AtomicVar`].
// Cost: O(n), n = size of the stored value.
pub(super) fn var_node(names: &NameScope, var: &AtomicVar) -> Result<RakuAstNode, ParseFailure> {
    match var {
        AtomicVar::Fetch { name } => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ApplyPrefix,
            fields: vec![
                node_field(Some("prefix"), prefix_op("⚛")),
                node_field(
                    Some("operand"),
                    view_expr(names, &temporize::variable_expr(name))?,
                ),
            ],
        }),
        AtomicVar::Store { name, value } => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ApplyInfix,
            fields: vec![
                node_field(
                    Some("left"),
                    view_expr(names, &temporize::variable_expr(name))?,
                ),
                node_field(Some("infix"), plain_infix("⚛=")),
                node_field(Some("right"), view_expr(names, value)?),
            ],
        }),
    }
}

/// The node of the atomic operator the call `name(args)` is, or `None` when it
/// is not one.
// Cost: O(n), n = size of the operands.
pub(super) fn view_node(
    names: &NameScope,
    name: &str,
    args: &[Expr],
) -> Option<Result<RakuAstNode, ParseFailure>> {
    // `(NaN)i` / `$x\i`: the imaginary-unit postfix operator over a term,
    // `ApplyPostfix(operand, Postfix "i")` like the literal `2i`.
    if name == "postfix:<i>"
        && let [operand] = args
    {
        return Some(
            super::view::postfix_operand(names, operand).map(|operand| RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::ApplyPostfix,
                fields: vec![
                    node_field(Some("operand"), operand),
                    node_field(Some("postfix"), postfix_op("i")),
                ],
            }),
        );
    }
    let atomic = atomic_op::recognize(name, args)?;
    Some((|| match atomic {
        Atomic::Unary {
            category: Category::Prefix,
            operator,
            operand,
        } => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ApplyPrefix,
            fields: vec![
                node_field(Some("prefix"), prefix_op(operator)),
                node_field(Some("operand"), view_expr(names, operand)?),
            ],
        }),
        Atomic::Unary {
            category: _,
            operator,
            operand,
        } => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ApplyPostfix,
            fields: vec![
                node_field(Some("operand"), postfix_operand(names, operand)?),
                node_field(Some("postfix"), postfix_op(operator)),
            ],
        }),
        Atomic::Binary {
            operator,
            left,
            right,
        } => Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ApplyInfix,
            fields: vec![
                node_field(Some("left"), view_expr(names, left)?),
                node_field(Some("infix"), plain_infix(operator)),
                node_field(Some("right"), view_expr(names, right)?),
            ],
        }),
    })())
}

/// The operator string of a `Prefix` / `Postfix` / `Infix` node, when it is an
/// atomic one.
fn atomic_operator(node: &RakuAstNode) -> Option<String> {
    let value = match node.class {
        RakuAstClass::Postfix => leaf_str(node, "operator").ok()?,
        RakuAstClass::Prefix | RakuAstClass::Infix => match positional_leaf(node).ok()?.view() {
            ValueView::Str(s) => s.to_string(),
            _ => return None,
        },
        _ => return None,
    };
    // `⚛−=` (U+2212 MINUS SIGN) is the same operator as `⚛-=`; the parser
    // builds the call under the ASCII spelling.
    value.contains('⚛').then(|| value.replace('\u{2212}', "-"))
}

/// The call the parser builds for the atomic operator `node` is, or `None`
/// when `node` is not one.
// Cost: O(n), n = size of the node.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Option<Result<Expr, ParseFailure>> {
    let (category, operator) = match node.class {
        RakuAstClass::ApplyPrefix => (
            Category::Prefix,
            atomic_operator(named_child(node, "prefix").ok()?)?,
        ),
        RakuAstClass::ApplyPostfix => (
            Category::Postfix,
            atomic_operator(named_child(node, "postfix").ok()?)?,
        ),
        RakuAstClass::ApplyInfix => (
            Category::Infix,
            atomic_operator(named_child(node, "infix").ok()?)?,
        ),
        _ => return None,
    };
    Some((|| {
        let operand_name = if category == Category::Infix {
            "left"
        } else {
            "operand"
        };
        let first = lower_expr(names, named_child(node, operand_name)?)?;
        match category {
            Category::Infix => {
                let right = lower_expr(names, named_child(node, "right")?)?;
                // `$x ⚛= v` writes the variable by name.
                if operator == "⚛="
                    && let Some(name) = first.container_var_key()
                {
                    return Ok(atomic_op::lower_var(AtomicVar::Store {
                        name,
                        value: right,
                    }));
                }
                Ok(atomic_op::operator_call(
                    category,
                    &operator,
                    vec![first, right],
                ))
            }
            // `⚛$x` reads the variable by name; an element goes through the
            // parser's element form.
            Category::Prefix if operator == "⚛" => match &first {
                Expr::Var(name) => Ok(atomic_op::lower_var(AtomicVar::Fetch {
                    name: name.clone(),
                })),
                other => crate::parser::atomic_elem_update("atomic-fetch", other)
                    .ok_or_else(|| super::view::unsupported("atomic fetch of this operand")),
            },
            _ => Ok(atomic_op::operator_call(category, &operator, vec![first])),
        }
    })())
}
