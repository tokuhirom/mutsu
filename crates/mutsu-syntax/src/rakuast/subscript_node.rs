//! The nodes of a subscript: a type application (`Array[Int]`) or a
//! postcircumfix that reads elements (`@x[0]`, `Array.[0]`).
use super::view::{node_field, statement_expression, view_expr};
use super::{Item, RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode, bareword};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::scope::NameScope;

/// `TARGET[INDEX]` / `TARGET{INDEX}` as `ApplyPostfix(operand, Postcircumfix::*Index)`,
/// with the assigned value as the postcircumfix's `assignee` when there is one.
pub(super) fn subscript_node(
    names: &NameScope,
    target: &Expr,
    index: &Expr,
    is_positional: bool,
    assignee: Option<&Expr>,
    colonpairs: Vec<Item>,
) -> Result<RakuAstNode, ParseFailure> {
    subscript_dims_node(
        names,
        target,
        std::slice::from_ref(index),
        is_positional,
        assignee,
        colonpairs,
    )
}

/// The dimensions of an `Expr::MultiDimIndex` as its subscript spells them.
/// The parser keeps `@a[|| @i]` (6.e: the list `@i` spread over the
/// dimensions) as the one dimension `@i`; rakudo 2026.09 spells it with the
/// `||` prefix, `SemiList(ApplyPrefix(Prefix::Multislice, @i))`. Several
/// dimensions are spelled as written.
// Cost: O(d), d = dimensions.
pub(super) fn splat_dimensions(dimensions: &[Expr]) -> std::borrow::Cow<'_, [Expr]> {
    match dimensions {
        [only] => std::borrow::Cow::Owned(vec![Expr::Unary {
            op: crate::token_kind::TokenKind::OrOr,
            expr: Box::new(only.clone()),
            word: false,
        }]),
        _ => std::borrow::Cow::Borrowed(dimensions),
    }
}

/// [`subscript_node`] over the dimensions of `@a[0;1]`: one statement of the
/// `SemiList` per dimension.
// Cost: O(n), n = nodes of the target and dimensions.
pub(super) fn subscript_dims_node(
    names: &NameScope,
    target: &Expr,
    dims: &[Expr],
    is_positional: bool,
    assignee: Option<&Expr>,
    colonpairs: Vec<Item>,
) -> Result<RakuAstNode, ParseFailure> {
    // `Array[Int]` / `Hash[Str, Int]`: a subscript on a type name is a type
    // application, not a subscript (measured on 2026.09).
    if is_positional
        && assignee.is_none()
        && colonpairs.is_empty()
        && let [dim] = dims
        && bareword::is_word_term(target)
        && let base = view_expr(names, target)?
        && base.class == RakuAstClass::TypeSimple
    {
        let items = dim.comma_items();
        let mut args = Vec::with_capacity(items.len());
        for item in items {
            args.push(node_field(None, view_expr(names, item)?));
        }
        return Ok(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::TypeParameterized,
            fields: vec![
                node_field(Some("base-type"), base),
                node_field(
                    Some("args"),
                    RakuAstNode {
                        origin: Default::default(),
                        class: RakuAstClass::ArgList,
                        fields: args,
                    },
                ),
            ],
        });
    }
    element_subscript_node(names, target, dims, is_positional, assignee, colonpairs)
}

pub(super) const DOTTED_INDEX: &str = "dotted-index";

/// Resolution may learn that the bare word names a caller's type.
/// `K.[0]` still means element access in that case.
// Cost: O(n), n = nodes of the target and index.
pub(super) fn dotted_index(
    names: &NameScope,
    target: &Expr,
    index: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    let mut node = element_subscript_node(
        names,
        target,
        std::slice::from_ref(index),
        true,
        None,
        Vec::new(),
    )?;
    node.origin.3 = Some(DOTTED_INDEX.into());
    Ok(node)
}

/// The postcircumfix node of a subscript that reads elements.
// Cost: O(n), n = nodes of the target and dimensions.
fn element_subscript_node(
    names: &NameScope,
    target: &Expr,
    dims: &[Expr],
    is_positional: bool,
    assignee: Option<&Expr>,
    colonpairs: Vec<Item>,
) -> Result<RakuAstNode, ParseFailure> {
    let mut statements = Vec::with_capacity(dims.len());
    for dim in dims {
        statements.push(node_field(
            None,
            statement_expression(view_expr(names, dim)?),
        ));
    }
    let semilist = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::SemiList,
        fields: statements,
    };
    let mut index_node = RakuAstNode {
        origin: Default::default(),
        class: if is_positional {
            RakuAstClass::PostcircumfixArrayIndex
        } else {
            RakuAstClass::PostcircumfixHashIndex
        },
        fields: vec![node_field(Some("index"), semilist)],
    };
    if !colonpairs.is_empty() {
        index_node.fields.push(RakuAstField {
            name: Some("colonpairs"),
            value: RakuAstFieldValue::List(colonpairs),
        });
    }
    if let Some(value) = assignee {
        index_node
            .fields
            .push(node_field(Some("assignee"), view_expr(names, value)?));
    }
    super::postfix_grouping::view_node(names, target, index_node)
}
