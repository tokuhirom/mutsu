//! `proto sub` / `proto method` <-> `RakuAST::Sub` / `RakuAST::Method` with
//! `multiness => "proto"`, in both directions.
//!
//! Measured on rakudo 2026.09: a proto is the ordinary routine node led by
//! `multiness => "proto"`. A body that is only `{*}` is `body => OnlyStar`
//! itself; a `{*}` among other statements is a `Statement::Expression` holding
//! an `OnlyStar`. The parser keeps the first as the `Whatever` term and the
//! second as the onlystar dispatch call (`Expr::onlystar_dispatch`).

use super::lower::{
    call_name_str, lower_routine_stmts, named_child, named_child_or_positional,
    routine_return_type, signature_positional_params,
};
use super::routine_traits::IsTraits;
use super::view::{leaf_field, routine_node, unsupported};
use super::{RakuAstClass, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, ParamDef, Stmt};
use crate::rakuast::Item;
use crate::rakuast::ItemView;
use crate::scope::NameScope;
use crate::symbol::Symbol;

/// The fields of a `Stmt::ProtoDecl` the RakuAST node is built from.
pub(super) struct ProtoDecl<'a> {
    pub spans: Option<&'a crate::ast::parsed::RoutineSpans>,
    pub name: Symbol,
    pub param_defs: &'a [ParamDef],
    pub return_type: Option<&'a str>,
    pub body: &'a [Stmt],
    pub is_export: bool,
    /// The declaration's trait names and its traits with their arguments.
    pub traits: (&'a [String], &'a [(String, Option<Expr>)]),
    pub is_method: bool,
    pub is_our: bool,
}

/// Whether a proto body is the bare `{*}`, ignoring line markers.
// Cost: O(n), n = statements in the body.
fn is_onlystar_body(body: &[Stmt]) -> bool {
    let mut statements = body
        .iter()
        .filter(|stmt| !matches!(stmt, Stmt::SetLine(..)) && !stmt.is_routine_traits());
    matches!(
        (statements.next(), statements.next()),
        (Some(Stmt::Expr(Expr::Whatever)), None)
    )
}

/// The `Sub` / `Method` node for a proto declaration.
// Cost: O(n), n = size of the declaration.
pub(super) fn view_node(
    names: &NameScope,
    proto: ProtoDecl<'_>,
) -> Result<RakuAstNode, ParseFailure> {
    let (trait_names, trait_args) = proto.traits;
    // A proto that adopts a slang's parse-time stand-in (ADR-19903) holds
    // that live object, as a method does ("method with an internal trait").
    if trait_args
        .iter()
        .any(|(t, _)| t.starts_with("__") && !crate::ast::routine_trait::is_core_mark(t))
    {
        return Err(unsupported("proto with an internal trait"));
    }
    let has_traits = !trait_names.is_empty() || !trait_args.is_empty();
    if has_traits && crate::ast::routine_trait::get(proto.body).is_none() {
        return Err(unsupported("proto with traits"));
    }
    let class = if proto.is_method {
        RakuAstClass::Method
    } else {
        RakuAstClass::Sub
    };
    let onlystar = is_onlystar_body(proto.body);
    let body: &[Stmt] = if onlystar { &[] } else { proto.body };
    let mut node = routine_node(
        names,
        class,
        &proto.name.resolve(),
        proto.param_defs,
        body,
        proto.return_type,
    )?;
    if onlystar {
        let field = node
            .fields
            .iter_mut()
            .find(|f| f.name == Some("body"))
            .ok_or_else(|| unsupported("proto without a body"))?;
        field.value = super::RakuAstFieldValue::Node(Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::OnlyStar,
            fields: Vec::new(),
        })));
    }
    // The traits are the ones the source wrote; `is export` is folded into
    // `is_export` / `export_tags`, which are not read back.
    if !super::routine_source::apply(names, &mut node, proto.body)? && proto.is_export {
        return Err(unsupported(
            "proto with `is export` and no written-trait record",
        ));
    }
    // Where the name, signature and block were written (`{*}` is the
    // `OnlyStar` in the block's place).
    super::routine_origins::apply(&mut node, proto.spans, proto.param_defs);
    node.fields
        .insert(0, leaf_field(Some("multiness"), Item::str_from("proto")));
    if proto.is_our {
        node.fields
            .insert(0, leaf_field(Some("scope"), Item::str_from("our")));
    }
    Ok(node)
}

/// Whether a routine node is a `proto`.
// Cost: O(f), f = fields of the node.
pub(super) fn is_proto(node: &RakuAstNode) -> bool {
    node.fields.iter().any(|f| {
        f.name == Some("multiness")
            && matches!(&f.value, super::RakuAstFieldValue::Node(v)
                if matches!(v.view(), ItemView::Str(s) if s == "proto"))
    })
}

/// A `proto` `Sub` / `Method` -> `Stmt::ProtoDecl`.
// Cost: O(n), n = size of the node.
pub(super) fn lower(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let is_our = match node.fields.iter().find(|f| f.name == Some("scope")) {
        None => false,
        Some(_) => match super::lower::leaf_str(node, "scope")?.as_str() {
            "our" => true,
            _ => return Err(super::lower::unsupported(node)),
        },
    };
    let name = call_name_str(node)?;
    let (params, param_defs) = signature_positional_params(names, node)?;
    let mut is_traits = IsTraits::default();
    let (return_type, mut custom_traits) = routine_return_type(names, node, Some(&mut is_traits))?;
    // The proto a slang's action worked on at parse time is the dispatcher
    // the class installs (ADR-19903, #19949), as for a method.
    if node.class == RakuAstClass::Method
        && let Some(stand_in) = crate::rakuast::model_hooks::minted_stand_in(node)
    {
        custom_traits.push((
            crate::rakuast::model_hooks::MINTED_ROUTINE_TRAIT.to_string(),
            Some(crate::ast::Expr::Host(stand_in)),
        ));
    }
    // ProtoDecl has no rw/raw execution flags, matching the parser's proto
    // construction. Retain those annotations in the source record below;
    // candidate declarations determine the returned container contract.
    let body_node = named_child(node, "body")?;
    let mut body = if body_node.class == RakuAstClass::OnlyStar {
        vec![Stmt::Expr(Expr::Whatever)]
    } else {
        lower_routine_stmts(names, named_child_or_positional(body_node)?)?
    };
    super::routine_source::retain(names, node, &mut body)?;
    Ok(Stmt::ProtoDecl {
        spans: None,
        is_hidden_from_backtrace: is_traits.is_hidden_from_backtrace,
        is_hoisted_copy: false,
        name: Symbol::intern(&name),
        params,
        param_defs,
        return_type,
        body,
        is_export: !is_traits.export_tags.is_empty(),
        export_tags: match is_traits.export_tags.as_slice() {
            [only] if only == "DEFAULT" => Vec::new(),
            _ => is_traits.export_tags,
        },
        custom_traits: custom_traits.iter().map(|(t, _)| t.clone()).collect(),
        trait_args: custom_traits,
        is_method: node.class == RakuAstClass::Method,
        is_our,
    })
}

/// The multiness a `Sub` / `Method` node was declared with (`"multi"`,
/// `"proto"`, `"only"`), `None` for a plain routine.
// Cost: O(f), f = fields of the node.
pub fn routine_multiness(node: &RakuAstNode) -> Option<String> {
    node.fields
        .iter()
        .any(|f| f.name == Some("multiness"))
        .then(|| super::lower::leaf_str(node, "multiness").ok())
        .flatten()
}

/// The parameters a routine node's signature declares, as the parser's
/// `ParamDef`s (no invocant: a node does not write the implicit one).
// Cost: O(n), n = size of the signature.
pub fn routine_param_defs(node: &RakuAstNode) -> Option<Vec<ParamDef>> {
    signature_positional_params(&NameScope::default(), node)
        .ok()
        .map(|(_, defs)| defs)
}
