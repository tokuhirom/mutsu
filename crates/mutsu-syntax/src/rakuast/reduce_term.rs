//! `Term::Reduce`: `[+] 1, 2` / `[Z+] @a, @b` / `[\R-] ...`.
//!
//! Measured against rakudo 2026.11:
//!
//! - the argument list holds the reduced list's elements (`[+] 1, 2` is
//!   `ArgList(IntLiteral(1), IntLiteral(2))`), not one comma `ApplyListInfix`;
//! - a metaoperator reduction carries the metaoperator node as its infix
//!   (`[Z+]` is `MetaInfix::Zip(Infix("+"))`, `[R-]` `MetaInfix::Reverse(...)`),
//!   where `[Z]` / `[X]` alone stay plain infixes; `[!after]` is
//!   `MetaInfix::Negate(Infix("after"))`, `[!=]` and `[!~~]` plain infixes;
//! - `[ff]` has a `FlipFlop` as its infix.
//!
//! mutsu keeps `Expr::Reduction { op, expr }` with the metaoperator as part of
//! the operator string and the list as one expression, so the view splits them
//! and the lowering joins them back.

use super::assign_reduction;
use super::function_meta;
use super::infix_func::infix_node;
use super::lower::{child_node, lower_expr, named_child, positional_leaf, unsupported};
use super::view::{node_field, view_expr};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

/// The metaoperator class a reduction operator's first letter names, and the
/// operator it wraps (`Z+` -> Zip over `+`), or `None` for a plain infix.
// Cost: O(1).
fn meta_split(op: &str) -> Option<(RakuAstClass, &str)> {
    // `[!=]` / `[!~~]`: operators of their own, not negations of `=`/`~~`.
    if matches!(op, "!=" | "!~~") {
        return None;
    }
    let class = match op.chars().next()? {
        '!' => RakuAstClass::MetaInfixNegate,
        'Z' => RakuAstClass::MetaInfixZip,
        'X' => RakuAstClass::MetaInfixCross,
        'R' => RakuAstClass::MetaInfixReverse,
        _ => return None,
    };
    let rest = &op[1..];
    (!rest.is_empty()).then_some((class, rest))
}

/// The metaoperator spelling of `class`.
// Cost: O(1).
fn meta_letter(class: RakuAstClass) -> Option<char> {
    match class {
        RakuAstClass::MetaInfixZip => Some('Z'),
        RakuAstClass::MetaInfixCross => Some('X'),
        RakuAstClass::MetaInfixReverse => Some('R'),
        RakuAstClass::MetaInfixNegate => Some('!'),
        _ => None,
    }
}

/// The infix node of `op`, which has no metaoperator: a `FunctionInfix` over
/// the routine `&name`, or over `term` where that is declared as `op`.
// Cost: O(n), n = nodes of the term.
fn base_node(
    names: &NameScope,
    op: &str,
    term: Option<&Expr>,
) -> Result<RakuAstNode, ParseFailure> {
    Ok(match (term, function_meta::routine_infix(op)) {
        (Some(term), _) => function_meta::infix_over(view_expr(names, term)?),
        (None, Some(routine)) => function_meta::infix_node(routine.name),
        (None, None) => infix_node(op),
    })
}

/// The `Term::Reduce` node of `[op] expr`.
// Cost: O(n), n = nodes of the reduced list.
pub(super) fn view(names: &NameScope, op: &str, expr: &Expr) -> Result<RakuAstNode, ParseFailure> {
    let (triangle, infix_op) = match op.strip_prefix('\\') {
        Some(stripped) => (true, stripped),
        None => (false, op),
    };
    let (term, expr) = match function_meta::declared_routine(op, expr) {
        Some((term, list)) => (Some(term), list),
        None => (None, expr),
    };
    let infix = match meta_split(infix_op) {
        _ if let Some(infix) = assign_reduction::read(infix_op) => infix.node(),
        Some((class, base)) => RakuAstNode {
            origin: Default::default(),
            class,
            fields: vec![node_field(None, base_node(names, base, term)?)],
        },
        None => base_node(names, infix_op, term)?,
    };
    let mut args = Vec::new();
    for item in expr.comma_items() {
        args.push(node_field(None, view_expr(names, item)?));
    }
    let arglist = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ArgList,
        fields: args,
    };
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::TermReduce,
        fields: vec![
            RakuAstField {
                name: Some("triangle"),
                value: RakuAstFieldValue::Node(Item::truth(triangle)),
            },
            node_field(Some("infix"), infix),
            node_field(Some("args"), arglist),
        ],
    })
}

/// `Term::Reduce` back to `Expr::Reduction`.
// Cost: O(n), n = nodes of the node.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    let infix = named_child(node, "infix")?;
    let mut op = String::new();
    let mut base = infix;
    if let Some(letter) = meta_letter(infix.class) {
        op.push(letter);
        base = super::lower::named_child_or_positional(infix)?;
    }
    let mut routine = None;
    match base.class {
        _ if let Some(assignment) = assign_reduction::operator_of(base) => {
            op.push_str(&assignment);
        }
        RakuAstClass::Infix | RakuAstClass::FlipFlop => match positional_leaf(base)?.view() {
            ItemView::Str(s) => op.push_str(s),
            _ => return Err(unsupported(node)),
        },
        RakuAstClass::FunctionInfix => {
            op.push('&');
            let term = super::lower::named_child_or_positional(base)?;
            routine = Some(lower_expr(names, term)?);
        }
        _ => return Err(unsupported(node)),
    }
    let triangle = super::lower::bool_field(node, "triangle")?;
    let args = named_child(node, "args")?;
    let mut items = Vec::with_capacity(args.fields.len());
    for field in &args.fields {
        items.push(lower_expr(names, child_node(&field.value)?)?);
    }
    let expr = match items.len() {
        1 => items.remove(0),
        _ => Expr::ArrayLiteral(items),
    };
    let (name, expr) = match routine {
        Some(routine) => function_meta::named_routine(routine, expr),
        None => (String::new(), expr),
    };
    let op = op + &name;
    let op = if triangle { format!("\\{op}") } else { op };
    assign_reduction::lower(&op, expr).map_err(super::compound::runtime_error)
}
