//! Callable signature constraints carried through the frontend round trip.
//!
//! Rakudo renders the whitespace `&cb (Int --> Str)` spelling as a parameter
//! sub-signature, but omits the `&cb:(Int --> Str)` constraint from `.raku`.
//! Keep the latter as model metadata, just like statement origins: dropping
//! it would silently change callback checking and multi dispatch. The parser
//! already distinguishes the two with `ParamDef::sub_signature`.

use super::lower::{lower_signature_parameters, named_child};
use super::view::{node_field, signature};
use super::{RakuAstField, RakuAstNode};
use crate::ast::ParamDef;
use crate::ast::parse_failure::ParseFailure;
use crate::scope::NameScope;

const CONSTRAINT: &str = "code-signature";

// Cost: O(s), s = size of the callable signature.
pub(super) fn attach_constraint(
    names: &NameScope,
    node: &mut RakuAstNode,
    def: &ParamDef,
    type_setting: bool,
) -> Result<(), ParseFailure> {
    if let Some((params, returns)) = &def.code_signature
        && def.sub_signature.is_none()
    {
        node.fields.push(node_field(
            Some(CONSTRAINT),
            signature(names, params, type_setting, returns.as_deref())?,
        ));
    }
    Ok(())
}

/// The return type the signature of the block `node` declares.
// Cost: O(f + t), f = fields of the signature, t = size of the type.
pub(super) fn block_return_type(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Option<String>, ParseFailure> {
    match named_child(node, "signature") {
        Ok(signature)
            if signature
                .fields
                .iter()
                .any(|field| field.name == Some("returns")) =>
        {
            let returns = named_child(signature, "returns")?;
            super::type_lower::return_constraint(names, node, returns).map(Some)
        }
        _ => Ok(None),
    }
}

/// Lower a pointy block without discarding its binding or return constraints.
// Cost: O(n), n = size of the block and signature.
pub(super) fn lower_pointy(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<crate::ast::Expr, ParseFailure> {
    use super::lower::{lower_block, signature_positional_params};
    use crate::ast::Expr;
    let (params, mut param_defs) = signature_positional_params(names, node)?;
    let body = lower_block(names, node)?;
    crate::ast::does_target::mark_does_targets("", &mut param_defs, &body);
    crate::ast::slurpy_elems::mark_exposed_slurpies(&mut param_defs, &body);
    let return_type = block_return_type(names, node)?;
    match params.len() {
        // Only a plain parameter fits `Lambda`; an optional (`$p?`),
        // slurpy (`*@a`, `|c`), trait-carrying or destructuring
        // (`-> [$a, $b]`) one keeps its `ParamDef`, as the parser does.
        1 if param_defs.first().is_some_and(|param| {
            return_type.is_none()
                // A sigilless pointy parameter needs its `ParamDef` so the
                // closure binder preserves the argument's container.
                && !param.sigilless
                && !param.name.starts_with(['@', '%', '&'])
                && !param.named
                && param.type_constraint.is_none()
                && param.type_capture.is_none()
                && param.default.is_none()
                && param.literal_value.is_none()
                && !param.optional_marker
                && param.no_traits()
                && param.sub_signature.is_none()
                && param.code_signature.is_none()
                && param.outer_sub_signature.is_none()
                && param.where_constraint.is_none()
                && param.shape_constraints.is_none()
                && !param.onearg
                && !param.slurpy
                && !param.double_slurpy
        }) =>
        {
            Ok(Expr::Lambda {
                param: params.into_iter().next().unwrap(),
                body,
                is_whatever_code: false,
                param_sigilless: param_defs.first().is_some_and(|pd| pd.sigilless),
            })
        }
        _ => Ok(Expr::AnonSubParams {
            params,
            param_defs,
            return_type,
            body,
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: false,
            declarator: crate::ast::RoutineDeclarator::PointyBlock,
        }),
    }
}

// Cost: O(1).
pub(super) fn is_metadata(field: &RakuAstField) -> bool {
    matches!(
        field.name,
        Some(
            CONSTRAINT
                | "multi-invocant"
                | "capture-invocant"
                | "label-value"
                | "export-term-name"
                | "shadowable-term-name"
                | "shadowable-term-fallback"
        )
    )
}

// Cost: O(s), s = size of the callable signature.
pub(super) fn lower_constraint(
    names: &NameScope,
    node: &RakuAstNode,
    def: &mut ParamDef,
) -> Result<(), ParseFailure> {
    let constraint = if node
        .fields
        .iter()
        .any(|field| field.name == Some(CONSTRAINT))
    {
        Some(named_child(node, CONSTRAINT)?)
    } else if def.name.starts_with('&') {
        named_child(node, "sub-signature").ok()
    } else {
        None
    };
    if let Some(signature) = constraint {
        let params = lower_signature_parameters(names, signature, node)?;
        let returns = if signature
            .fields
            .iter()
            .any(|field| field.name == Some("returns"))
        {
            Some(super::type_lower::return_constraint(
                names,
                node,
                named_child(signature, "returns")?,
            )?)
        } else {
            None
        };
        def.code_signature = Some((params, returns));
    }
    Ok(())
}

/// The `type` of a bare `::T` parameter: its nominal type with the smiley
/// (`Any:U ::T`), or the implicit `Any` of a setting-typed signature.
// Cost: O(t), t = size of the type's spelling.
pub(super) fn bare_capture_type(
    names: &NameScope,
    def: &ParamDef,
    type_setting: bool,
) -> Result<Option<RakuAstNode>, ParseFailure> {
    // A `::T` spelled as the type constraint itself (`type_capture` unset) is
    // the capture, not a nominal type.
    match def.type_constraint.as_deref() {
        Some(t) if def.type_capture.is_some() => super::view::build_type_node(names, t).map(Some),
        _ => Ok(type_setting.then(super::view::type_setting_any)),
    }
}
