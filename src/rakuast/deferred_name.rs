//! Preserve the parser's runtime choices for names supplied by EXPORT hooks.

use super::lower::{leaf_str, lower_expr, unsupported};
use super::view::{leaf_field, view_expr, view_literal};
use super::{RakuAstFieldValue, RakuAstNode};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::Item;
use crate::scope::NameScope;
use crate::symbol::Symbol;
use crate::value::ItemValueExt;
use crate::value::LiteralValueExt;

// Cost: O(n), n = nodes of the fallback expression.
pub(super) fn view_node(
    names: &NameScope,
    expr: &Expr,
) -> Option<Result<RakuAstNode, ParseFailure>> {
    match expr {
        Expr::ExportTermOrCall { name, call } => Some(view_expr(names, call).map(|mut node| {
            node.fields.push(leaf_field(
                Some("export-term-name"),
                Item::str(name.resolve()),
            ));
            node
        })),
        Expr::ShadowableTermKeyword { name, value } => {
            let value = value.to_value();
            Some(view_literal(names, &value).map(|mut node| {
                node.fields.push(leaf_field(
                    Some("shadowable-term-name"),
                    Item::str(name.resolve()),
                ));
                node.fields.push(leaf_field(
                    Some("shadowable-term-fallback"),
                    Item::from_value(&value),
                ));
                node
            }))
        }
        _ => None,
    }
}

// Cost: O(n), n = nodes of the fallback expression.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Option<Result<Expr, ParseFailure>> {
    if node
        .fields
        .iter()
        .any(|field| field.name == Some("export-term-name"))
    {
        return Some((|| {
            let name = Symbol::intern(&leaf_str(node, "export-term-name")?);
            let mut call = node.clone();
            call.fields
                .retain(|field| field.name != Some("export-term-name"));
            Ok(Expr::ExportTermOrCall {
                name,
                call: Box::new(lower_expr(names, &call)?),
            })
        })());
    }
    if node
        .fields
        .iter()
        .any(|field| field.name == Some("shadowable-term-name"))
    {
        return Some((|| {
            let name = Symbol::intern(&leaf_str(node, "shadowable-term-name")?);
            let value = node
                .fields
                .iter()
                .find_map(|field| match &field.value {
                    RakuAstFieldValue::Node(value)
                        if field.name == Some("shadowable-term-fallback") =>
                    {
                        Some(crate::ast::Literal::from(value.clone()))
                    }
                    _ => None,
                })
                .ok_or_else(|| unsupported(node))?;
            Ok(Expr::ShadowableTermKeyword { name, value })
        })());
    }
    None
}
