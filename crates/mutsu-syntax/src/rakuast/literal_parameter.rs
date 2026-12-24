//! Literal-value parameters shared by routine, pointy and signature forms.

use super::view::{build_type_node, leaf_field, node_field, unsupported};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::ParamDef;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

/// The parser's name for a literal-value parameter.
pub(super) const NAME: &str = crate::ast::LITERAL_PARAM;

/// The type Rakudo records beside a scalar literal parameter value. Mutsu
/// stores large rational literals in more than one representation, but all of
/// them are Raku `Rat` values at this boundary.
// Cost: O(1).
pub(super) fn value_type(value: &Item) -> Option<&'static str> {
    match value.view() {
        ItemView::Int(_) | ItemView::BigInt(_) => Some("Int"),
        ItemView::Num(_) => Some("Num"),
        ItemView::Rat(..) | ItemView::BigRat(..) => Some("Rat"),
        ItemView::Complex(..) => Some("Complex"),
        ItemView::Str(_) => Some("Str"),
        _ => None,
    }
}

/// `sub f(<1+2i>)` and other scalar literal parameters have no target, and
/// carry the literal's Raku type and value, with the default and the `where`
/// clause that may follow it (`1 where 1`, `1 = 1`).
// Cost: O(n), n = size of the default and the constraint.
pub(super) fn view_node(
    names: &NameScope,
    pd: &ParamDef,
    value: &Item,
) -> Result<RakuAstNode, ParseFailure> {
    if !pd.is_literal() {
        return Err(unsupported("literal-value parameter of another kind"));
    }
    let inferred =
        value_type(value).ok_or_else(|| unsupported("literal-value parameter of another kind"))?;
    let type_name = pd.type_constraint.as_deref().unwrap_or(inferred);
    let mut fields = vec![node_field(Some("type"), build_type_node(names, type_name)?)];
    match &pd.default {
        Some(default) => fields.push(node_field(
            Some("default"),
            super::view::view_expr(names, default)?,
        )),
        None => fields.push(RakuAstField {
            name: Some("optional"),
            value: RakuAstFieldValue::Node(Item::truth(false)),
        }),
    }
    fields.extend(super::parameter_traits::parameter_traits(names, pd)?);
    if let Some(constraint) = &pd.where_constraint {
        fields.push(node_field(
            Some("where"),
            super::view::view_expr(names, constraint)?,
        ));
    }
    fields.push(leaf_field(Some("value"), value.clone()));
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::Parameter,
        fields,
    })
}

/// `-> True where 1 { }`: the parser keeps the `Bool` as the literal and the
/// constraint beside it; rakudo's tree has a parameter whose type is named
/// `True`. `None` for any other literal parameter.
// Cost: O(n), n = size of the parameter.
fn constrained_bool(pd: &ParamDef) -> Option<ParamDef> {
    let literal = pd.literal_value.as_ref()?;
    let crate::ast::LitView::Bool(value) = literal.view() else {
        return None;
    };
    Some(ParamDef {
        name: crate::ast::TYPE_ONLY_PARAM.to_string(),
        target: crate::ast::ParamTarget::TypeOnly,
        type_constraint: Some(if value { "True" } else { "False" }.to_string()),
        literal_value: None,
        required: true,
        ..pd.clone()
    })
}

/// `sub f(Inf)` / `sub f(NaN)`: the parser reads the literal as a type-only
/// parameter of type `Inf` / `NaN` (which dispatch treats as the value);
/// rakudo's tree has a `Num` parameter with that value.
// Cost: O(1).
pub(super) fn special_num(pd: &ParamDef) -> Option<f64> {
    if pd.target != crate::ast::ParamTarget::TypeOnly || pd.literal_value.is_some() || pd.named {
        return None;
    }
    match pd.type_constraint.as_deref()? {
        "Inf" => Some(f64::INFINITY),
        "NaN" => Some(f64::NAN),
        _ => None,
    }
}

/// The view of a parameter written as a value's name, or `None` for any other
/// parameter: `sub f(Inf)` / `sub f(NaN)` is a literal parameter, while
/// `sub f(True)` is one whose type is named `True`.
// Cost: O(1).
pub(super) fn named_value_view(
    names: &NameScope,
    pd: &ParamDef,
    type_setting: bool,
) -> Option<Result<RakuAstNode, ParseFailure>> {
    if let Some(named) = constrained_bool(pd) {
        return Some(super::view::parameter(names, &named, type_setting));
    }
    if let Some(name) = pd.bool_literal_name() {
        let named = ParamDef {
            type_constraint: Some(name.to_string()),
            where_constraint: None,
            ..pd.clone()
        };
        return Some(super::view::parameter(names, &named, type_setting));
    }
    let num = special_num(pd)?;
    let literal = ParamDef {
        name: NAME.to_string(),
        target: crate::ast::ParamTarget::Literal,
        type_constraint: None,
        ..pd.clone()
    };
    Some(view_node(names, &literal, &Item::num(num)))
}

/// The parser's type name for a `Num` literal parameter it reads as a type
/// (`Inf`, `NaN`), the inverse of [`special_num`].
// Cost: O(1).
pub(super) fn special_num_name(value: &Item) -> Option<&'static str> {
    match value.view() {
        ItemView::Num(f) if f.is_nan() => Some("NaN"),
        ItemView::Num(f) if f == f64::INFINITY => Some("Inf"),
        _ => None,
    }
}
