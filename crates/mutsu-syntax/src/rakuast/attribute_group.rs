//! Parenthesized `has` declarations as one source RakuAST signature.

use super::view::{build_type_node, leaf_field, node_field, unsupported};
use super::{RakuAstClass as C, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::Stmt;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

const ATTRIBUTES: &str = "attribute-group-members";

/// Build Rakudo's `VarDeclaration::Signature` shape and retain the individual
/// declarations as hidden semantic metadata, since traits on a grouped `has`
/// are not printed in Rakudo's constructor-form gist.
// Cost: O(a), a = total size of the attribute declarations and their expressions.
pub(super) fn to_signature(
    names: &NameScope,
    common_type: Option<&str>,
    attributes: &[Stmt],
) -> Result<RakuAstNode, ParseFailure> {
    let mut parameters = Vec::with_capacity(attributes.len());
    let mut members = Vec::with_capacity(attributes.len());
    for attribute in attributes {
        let Stmt::HasDecl {
            name,
            sigil,
            is_public,
            is_alias,
            type_constraint,
            type_smiley,
            ..
        } = attribute
        else {
            return Err(unsupported("grouped attribute declaration"));
        };
        let spelling = if *is_alias {
            format!("{sigil}{}", name.resolve())
        } else {
            format!(
                "{sigil}{}{}",
                if *is_public { "." } else { "!" },
                name.resolve()
            )
        };
        let target = RakuAstNode {
            origin: Default::default(),
            class: C::ParameterTargetVar,
            fields: vec![leaf_field(Some("name"), Item::str(spelling))],
        };
        let mut parameter = Vec::with_capacity(3);
        if common_type.is_none()
            && let Some(ty) = type_constraint
        {
            let ty = match type_smiley {
                Some(smiley) => format!("{ty}:{smiley}"),
                None => ty.clone(),
            };
            parameter.push(node_field(Some("type"), build_type_node(names, &ty)?));
        }
        parameter.push(node_field(Some("target"), target));
        parameter.push(leaf_field(Some("optional"), Item::truth(false)));
        parameters.push(Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class: C::Parameter,
            fields: parameter,
        })));
        let Some(member) = super::attribute_decl::view_node(names, attribute)? else {
            return Err(unsupported("grouped attribute declaration"));
        };
        let expression = super::lower::named_child(&member, "expression")?;
        members.push(Item::rakuast(Box::new(expression.clone())));
    }

    let mut signature_fields = vec![RakuAstField {
        name: Some("parameters"),
        value: RakuAstFieldValue::List(parameters),
    }];
    if let Some(ty) = common_type {
        signature_fields.push(node_field(Some("returns"), build_type_node(names, ty)?));
    }
    let mut fields = vec![node_field(
        Some("signature"),
        RakuAstNode {
            origin: Default::default(),
            class: C::Signature,
            fields: signature_fields,
        },
    )];
    fields.push(leaf_field(Some("scope"), Item::str("has".to_string())));
    if let Some(ty) = common_type {
        fields.push(node_field(Some("type"), build_type_node(names, ty)?));
    }
    fields.push(RakuAstField {
        name: Some(ATTRIBUTES),
        value: RakuAstFieldValue::List(members),
    });
    Ok(RakuAstNode {
        origin: Default::default(),
        class: C::VarDeclarationSignature,
        fields,
    })
}

/// Rakudo displays the declaration before a colon argument list and hides
/// declarations parsed from that list. Preserve those declarations as hidden
/// model metadata so evaluating the RakuAST still installs them. The result is
/// the statement of the visible declaration: a modifier written after the
/// whole statement (`has Int $.a: has Str $.b = 1 if 1`) is on it.
// Cost: O(a), a = total size of the declarations and expressions in the colon argument list.
pub(super) fn view_colon(
    names: &NameScope,
    attributes: &[Stmt],
) -> Result<RakuAstNode, ParseFailure> {
    let Some(visible) = attributes.last() else {
        return Err(unsupported("empty attribute colon argument list"));
    };
    let mut statement = member_statement(names, visible)?;
    let mut members = Vec::with_capacity(attributes.len());
    for attribute in attributes {
        let member = member_statement(names, attribute)?;
        members.push(Item::rakuast(Box::new(
            super::lower::named_child(&member, "expression")?.clone(),
        )));
    }
    let Some(field) = statement
        .fields
        .iter_mut()
        .find(|field| field.name == Some("expression"))
    else {
        return Err(unsupported("attribute colon argument list"));
    };
    let RakuAstFieldValue::Node(value) = &field.value else {
        return Err(unsupported("attribute colon argument list"));
    };
    let ItemView::RakuAst(declaration) = value.view() else {
        return Err(unsupported("attribute colon argument list"));
    };
    let mut declaration = declaration.clone();
    declaration.fields.push(RakuAstField {
        name: Some(ATTRIBUTES),
        value: RakuAstFieldValue::List(members),
    });
    field.value = RakuAstFieldValue::Node(Item::rakuast(Box::new(declaration)));
    Ok(statement)
}

/// The statement a member of a colon argument list is: a plain `has`, or one
/// that carries statement modifiers.
fn member_statement(names: &NameScope, member: &Stmt) -> Result<RakuAstNode, ParseFailure> {
    match member {
        Stmt::HasDecl { .. } => super::attribute_decl::view_node(names, member)?,
        _ => super::view::view_stmt(names, member)?,
    }
    .ok_or_else(|| unsupported("attribute colon argument list"))
}

/// Lower the hidden members back through the parser's shared class-body
/// expansion, retaining traits and attribute-specific runtime behavior.
// Cost: O(a), a = total size of attribute declarations and their expressions.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let Some(field) = node
        .fields
        .iter()
        .find(|field| field.name == Some(ATTRIBUTES))
    else {
        return Err(unsupported(
            "signature declaration without grouped attributes",
        ));
    };
    let RakuAstFieldValue::List(members) = &field.value else {
        return Err(unsupported("grouped attribute metadata"));
    };
    let mut attributes = Vec::with_capacity(members.len());
    for member in members {
        let ItemView::RakuAst(member) = member.view() else {
            return Err(unsupported("grouped attribute metadata"));
        };
        attributes.push(super::attribute_decl::lower(names, member)?);
    }
    // The list's own type is the one every member has.
    let common_type = match attributes.first() {
        Some(Stmt::HasDecl {
            type_constraint: Some(ty),
            type_smiley,
            ..
        }) if node.fields.iter().any(|field| field.name == Some("type")) => {
            Some(match type_smiley {
                Some(smiley) => format!("{ty}:{smiley}"),
                None => ty.clone(),
            })
        }
        _ => None,
    };
    super::conditional_lower::lower_parsed(
        names,
        crate::ast::parsed::ParsedStmt::AttributeGroup {
            common_type,
            members: attributes,
        },
    )
}

/// Lower an attribute declaration and its hidden colon-argument declarations.
// Cost: O(a), a = total size of declarations and expressions in the colon argument list.
pub(super) fn lower_colon(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let Some(field) = node
        .fields
        .iter()
        .find(|field| field.name == Some(ATTRIBUTES))
    else {
        return Err(unsupported("attribute without colon metadata"));
    };
    let RakuAstFieldValue::List(members) = &field.value else {
        return Err(unsupported("attribute colon metadata"));
    };
    let mut attributes = Vec::with_capacity(members.len());
    for member in members {
        let ItemView::RakuAst(member) = member.view() else {
            return Err(unsupported("attribute colon metadata"));
        };
        attributes.push(super::attribute_decl::lower(names, member)?);
    }
    super::conditional_lower::lower_parsed(
        names,
        crate::ast::parsed::ParsedStmt::AttributeColonArglist(attributes),
    )
}

// Cost: O(1).
pub(super) fn is_metadata(field: &RakuAstField) -> bool {
    field.name == Some(ATTRIBUTES)
}
