//! `react { … }`, `whenever SUPPLY BLOCK` and `done` across the RakuAST
//! boundary, in both directions.
//!
//! Measured on rakudo 2026.09:
//! - `react { … }` is a `StatementPrefix::React` around its `Block`;
//! - `whenever S { … }` is a `Statement::Whenever(trigger => S, body =>
//!   Block)`, and `whenever S -> $v { … }` has a `PointyBlock` body;
//! - `done` is a `Call::Name::WithoutParentheses`.
//!
//! The parser takes a `whenever`'s pointy block apart into the statement's
//! `params` / `param_defs` / `body`, the way `Expr::Lambda` and
//! `Expr::AnonSubParams` hold them, so the view rebuilds that expression
//! for the body and the lowering takes it apart again. It records `done` and
//! `done()` as the same `Stmt::ReactDone`; that renders as the bare call,
//! which lowers to the bare word the compiler reads as the completion unless
//! a lexical `&done` shadows it.

use super::lower::{lower_block, lower_expr, named_child, named_child_or_positional};
use super::view::{block_node, blockoid, name_from_identifier, node_field, true_field, view_expr};
use super::{RakuAstClass, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, ParamDef, RoutineDeclarator, Stmt};
use crate::scope::NameScope;

/// `react { body }`, or `react STATEMENT` (`blorst`), whose one statement the
/// node holds directly.
// Cost: O(n), n = size of the body.
pub(super) fn view_react(
    names: &NameScope,
    body: &[Stmt],
    blorst: bool,
) -> Result<RakuAstNode, ParseFailure> {
    let blorst = match (blorst, body) {
        (false, _) => block_node(names, body)?,
        (
            true,
            [
                Stmt::Whenever {
                    supply,
                    params,
                    param_defs,
                    body,
                },
            ],
        ) => view_whenever(names, supply, params, param_defs, body)?,
        // `react STATEMENT` holds the statement itself (#18801).
        (true, [stmt]) => super::view::view_stmt(names, stmt)?
            .ok_or_else(|| super::view::unsupported("an empty react statement"))?,
        (true, _) => return Err(super::view::unsupported("react with a statement body")),
    };
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::StatementPrefixReact,
        fields: vec![node_field(None, blorst)],
    })
}

/// The pointy-block or bare-block expression a `whenever`'s parts came from.
fn whenever_block(params: &[String], param_defs: &[ParamDef], body: &[Stmt]) -> Expr {
    match (params, param_defs) {
        ([param], []) => Expr::Lambda {
            param: param.clone(),
            body: body.to_vec(),
            is_whatever_code: false,
            param_sigilless: false,
        },
        _ => Expr::AnonSubParams {
            params: params.to_vec(),
            param_defs: param_defs.to_vec(),
            return_type: None,
            body: body.to_vec(),
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: false,
            declarator: RoutineDeclarator::Block,
        },
    }
}

/// `whenever SUPPLY BLOCK`.
// Cost: O(n), n = size of the statement.
pub(super) fn view_whenever(
    names: &NameScope,
    supply: &Expr,
    params: &[String],
    param_defs: &[ParamDef],
    body: &[Stmt],
) -> Result<RakuAstNode, ParseFailure> {
    // A bare block topicalizes the emitted value, which rakudo marks with
    // three flags ahead of the body.
    let block = if params.is_empty() && param_defs.is_empty() {
        RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::Block,
            fields: vec![
                true_field("implicit-topic"),
                true_field("required-topic"),
                true_field("may-have-signature"),
                node_field(Some("body"), blockoid(names, body)?),
            ],
        }
    } else {
        view_expr(names, &whenever_block(params, param_defs, body))?
    };
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::StatementWhenever,
        fields: vec![
            node_field(Some("trigger"), view_expr(names, supply)?),
            node_field(Some("body"), block),
        ],
    })
}

/// `supply { body }` -> `StatementPrefix::Supply(Block)`.
// Cost: O(n), n = size of the body.
pub(super) fn view_supply(names: &NameScope, body: &[Stmt]) -> Result<RakuAstNode, ParseFailure> {
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::StatementPrefixSupply,
        fields: vec![node_field(None, block_node(names, body)?)],
    })
}

/// `StatementPrefix::Supply(Block)` -> the parser's expansion of the block.
// Cost: O(n), n = size of the node.
pub(super) fn lower_supply(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    let block = named_child_or_positional(node)?;
    if block.class != RakuAstClass::Block {
        // `supply STATEMENT`: the statement is the whole body (#18801).
        let body = vec![super::lower::lower_stmt(names, block)?];
        return Ok(super::supply_lower::supply_method_call(body));
    }
    super::lower::with_block_scope(names, block, |body| {
        Ok(super::supply_lower::supply_method_call(body))
    })
}

/// `done`, as the bare call rakudo parses it to.
pub(super) fn view_done() -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::CallNameWithoutParentheses,
        fields: vec![node_field(Some("name"), name_from_identifier("done"))],
    }
}

/// `StatementPrefix::React` -> `Stmt::React`.
// Cost: O(n), n = size of the node.
pub(super) fn lower_react(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let blorst = named_child_or_positional(node)?;
    let (body, is_blorst) = match blorst.class {
        RakuAstClass::Block => (lower_block(names, blorst)?, false),
        RakuAstClass::StatementWhenever => (vec![lower_whenever(names, blorst)?], true),
        _ => (vec![super::lower::lower_stmt(names, blorst)?], true),
    };
    Ok(Stmt::React {
        body,
        blorst: is_blorst,
    })
}

/// `Statement::Whenever` -> `Stmt::Whenever`.
// Cost: O(n), n = size of the node.
pub(super) fn lower_whenever(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let supply = lower_expr(names, named_child(node, "trigger")?)?;
    let block = named_child(node, "body")?;
    if block.class == RakuAstClass::Block {
        return Ok(Stmt::Whenever {
            supply,
            params: Vec::new(),
            param_defs: Vec::new(),
            body: lower_block(names, block)?,
        });
    }
    let (params, param_defs, body) = match lower_expr(names, block)? {
        Expr::Lambda {
            param,
            body,
            param_sigilless,
            ..
        } => {
            let defs = if param_sigilless {
                let mut def = super::lower::positional_param(&param);
                def.sigilless = true;
                def.mark_block_param();
                vec![def]
            } else {
                Vec::new()
            };
            (vec![param], defs, body)
        }
        Expr::AnonSubParams {
            params,
            param_defs,
            body,
            ..
        } => (params, param_defs, body),
        _ => return Err(super::lower::unsupported(node)),
    };
    Ok(Stmt::Whenever {
        supply,
        params,
        param_defs,
        body,
    })
}
