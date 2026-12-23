//! Executable and written `is` traits of modules and packages.

use super::lower::{list_field, named_child};
use super::view::unsupported;
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, Stmt};
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

// Cost: O(a + t), a = constructor arguments, t = traits.
pub(super) fn construct(
    names: &NameScope,
    name: &str,
    args: &[Item],
) -> Option<Result<Item, ParseFailure>> {
    let class = match name {
        "RakuAST::Module" => RakuAstClass::Module,
        "RakuAST::Package" => RakuAstClass::Package,
        _ => return None,
    };
    Some((|| {
        let mut fields = Vec::new();
        if let Some(scope) = super::named_arg(args, "scope") {
            if !matches!(scope.view(), ItemView::Str(_)) {
                return Err(ParseFailure::new(format!("{name}.new expects a Str scope")));
            }
            if !scope.to_string_value().is_empty() {
                fields.push(RakuAstField {
                    name: Some("scope"),
                    value: RakuAstFieldValue::Node(scope),
                });
            }
        }
        if let Some(value) = super::named_arg(args, "name") {
            super::require_rakuast_class(&value, RakuAstClass::Name, name)?;
            fields.push(RakuAstField {
                name: Some("name"),
                value: RakuAstFieldValue::Node(value),
            });
        }
        if let Some(value) = super::named_arg(args, "traits") {
            let items = value
                .as_list_items()
                .ok_or_else(|| ParseFailure::new(format!("{name}.new expects a traits list")))?;
            let mut traits = Vec::new();
            traits
                .try_reserve(items.len())
                .map_err(|_| ParseFailure::new("RakuAST: package trait list is too large"))?;
            for item in items.iter() {
                let item = item.deref_container();
                super::require_any_rakuast(&item, name, "traits")?;
                traits.push(item);
            }
            if !traits.is_empty() {
                fields.push(RakuAstField {
                    name: Some("traits"),
                    value: RakuAstFieldValue::List(traits),
                });
            }
        }
        let body = super::named_arg(args, "body").unwrap_or_else(|| {
            Item::rakuast(Box::new(
                super::view::block_node(names, &[]).expect("empty block is supported"),
            ))
        });
        super::require_rakuast_class(&body, RakuAstClass::Block, name)?;
        fields.push(RakuAstField {
            name: Some("body"),
            value: RakuAstFieldValue::Node(body),
        });
        Ok(Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class,
            fields,
        })))
    })())
}

pub(super) fn apply(
    names: &NameScope,
    node: &mut RakuAstNode,
    traits: &[(String, Option<Expr>)],
    body: &[Stmt],
) -> Result<(), ParseFailure> {
    if super::routine_source::apply(names, node, body)? || traits.is_empty() {
        return Ok(());
    }
    // The traits are the ones the source wrote, in written order; the custom
    // traits the parser folded them into are not read back.
    Err(unsupported("package traits without a written-trait record"))
}

pub(super) fn has_export(node: &RakuAstNode) -> bool {
    list_field(node, "traits").unwrap_or(&[]).iter().any(|item| {
        let ItemView::RakuAst(trait_node) = item.view() else { return false };
        if trait_node.class != RakuAstClass::TraitIs { return false; }
        named_child(trait_node, "name").ok().is_some_and(|name| {
            matches!(super::name_parts::name_shape(name), Some(super::name_parts::NameShape::Identifier(name)) if name == "export")
        })
    })
}

pub(super) fn lower(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Vec<(String, Option<Expr>)>, ParseFailure> {
    if !node.fields.iter().any(|field| field.name == Some("traits")) {
        return Ok(Vec::new());
    }
    let mut result = Vec::new();
    for item in list_field(node, "traits")? {
        let ItemView::RakuAst(item) = item.view() else {
            return Err(super::lower::unsupported(node));
        };
        // `will complain` on a module: nothing reads it.
        if super::will_trait::is_complain(item) {
            continue;
        }
        if item.class != RakuAstClass::TraitIs {
            return Err(unsupported("non-is package trait"));
        }
        let name = if let Ok(ty) = named_child(item, "type") {
            super::type_lower::type_constraint(names, node, ty)?
        } else {
            let name = named_child(item, "name")?;
            let Some(super::name_parts::NameShape::Identifier(name)) =
                super::name_parts::name_shape(name)
            else {
                return Err(super::lower::unsupported(node));
            };
            name.to_string()
        };
        let argument = named_child(item, "argument")
            .ok()
            .map(|argument| {
                if argument.class == RakuAstClass::QuotedString {
                    super::lower::lower_expr(names, argument)
                } else {
                    super::attribute::lower_paren_argument(names, node, argument)
                }
            })
            .transpose()?;
        if !matches!(name.as_str(), "export" | "DEPRECATED") {
            result.push((name, argument));
        }
    }
    Ok(result)
}
