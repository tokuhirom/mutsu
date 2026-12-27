use super::*;

use super::conditional_binding::parse_if_binding_params;
use crate::ast::parsed::{
    BlockParams, ClauseKind, Conditional, ConditionalClause, ConditionalKind, ParsedBlock,
};

pub(super) fn conditional_expr(input: &str) -> PResult<'_, Expr> {
    block_header(input, conditional_expr_inner)
}

fn conditional_expr_inner(input: &str) -> PResult<'_, Expr> {
    match parse_comma_or_expr(input) {
        Ok((rest, cond)) => {
            let (tail, _) = ws(rest)?;
            if condition_has_assignment_tail(tail)
                && let Ok((assign_rest, assign_cond)) =
                    super::super::assign::try_parse_assign_expr(input)
            {
                return Ok((assign_rest, assign_cond));
            }
            Ok((rest, cond))
        }
        Err(error) => more_specific(error, condition_expr_inner(input)),
    }
}

pub fn if_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("if", input).ok_or_else(|| PError::expected("if statement"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, condition) = conditional_expr(rest)?;
    let (rest, _) = ws(rest)?;
    let (rest, then) = if_clause_block(rest)?;
    let rest_before_ws = rest;
    let (rest, _) = ws(rest)?;
    let (rest, (clauses, else_block)) = parse_elsif_chain(rest)?;
    // With no `elsif`/`else`, the whitespace after the block is not the
    // statement's: `do if 1 { } <=> 1` must not see `<=>` as a glued subscript.
    let rest = if clauses.is_empty() && else_block.is_none() {
        rest_before_ws
    } else {
        rest
    };
    let node = Conditional {
        kind: ConditionalKind::If,
        condition,
        then,
        clauses,
        else_block,
    };
    let stmt = super::parsed_block::finish(crate::ast::parsed::ParsedStmt::Conditional(node))
        .map_err(PError::from_runtime)?;
    Ok((rest, stmt))
}

/// The block of an `if` / `elsif` / `else` / `unless` clause, with the
/// pointy parameters that bind the tested value (`-> $v { }`).
// Cost: O(n), n = length of the block's source.
fn if_clause_block(input: &str) -> PResult<'_, ParsedBlock> {
    let start = input;
    let (rest, binding_params) = parse_if_binding_params(input)?;
    let (rest, _) = ws(rest)?;
    let params = match binding_params {
        Some(defs) => {
            crate::parser::stmt::sub::validate_pointy_params(
                &defs,
                crate::parser::stmt::sub::signature_place::after_arrow(start),
            )?;
            BlockParams::List(defs)
        }
        None => BlockParams::None,
    };
    super::parsed_block::parsed_block(start, rest, params)
}

/// `else if` is a C-ism; Raku spells it `elsif`. Raise the dedicated
/// `X::Syntax::Malformed::Elsif` with Raku's exact diagnostic message.
fn malformed_elsif_error() -> PError {
    let msg = "In Raku, please use \"elsif' instead of \"else if\"".to_string();
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::Malformed::Elsif"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// The `elsif` / `orwith` clauses and the `else` block after a conditional's
/// first block.
pub fn parse_elsif_chain(
    input: &str,
) -> PResult<'_, (Vec<ConditionalClause>, Option<ParsedBlock>)> {
    let mut rest = input;
    let mut clauses = Vec::new();
    let mut after_orwith = false;
    // The end of the last clause's block, before the whitespace after it.
    let mut last_block_end = None;

    loop {
        if let Some(r) = keyword("elsif", rest) {
            // Rakudo accepts the condition immediately after the keyword, as
            // in `elsif($condition)`.  The opening parenthesis is still the
            // condition expression here, not a call to `elsif`.
            let (r, _) = ws(r)?;
            let (r, condition) = conditional_expr(r)?;
            let (r, _) = ws(r)?;
            let (r, then) = if_clause_block(r)?;
            last_block_end = Some(r);
            let (r, _) = ws(r)?;
            clauses.push(ConditionalClause {
                kind: ClauseKind::Elsif,
                condition,
                then,
            });
            after_orwith = false;
            rest = r;
            continue;
        }
        if let Some(r) = keyword("orwith", rest) {
            let (r, _) = ws1(r)?;
            let (r, condition) = block_condition(r)?;
            let (r, _) = ws(r)?;
            let (r, then) = topic_clause_block(r)?;
            last_block_end = Some(r);
            let (r, _) = ws(r)?;
            clauses.push(ConditionalClause {
                kind: ClauseKind::Orwith,
                condition,
                then,
            });
            after_orwith = true;
            rest = r;
            continue;
        }
        break;
    }

    if let Some(after) = keyword("elseif", rest) {
        return Err(malformed_elsif_error().or_at(after));
    }
    if let Some(r) = keyword("else", rest) {
        let (r, _) = ws(r)?;
        // `else if ...` is the C-style spelling of `elsif`; Raku rejects it with a
        // dedicated, helpful diagnostic (X::Syntax::Malformed::Elsif) rather than a
        // generic "expected '{'" parse error.
        if let Some(after) = keyword("if", r) {
            return Err(malformed_elsif_error().or_at(after));
        }
        // The `else` of an `orwith` topicalizes the last tested value.
        let (r, block) = if after_orwith {
            topic_clause_block(r)?
        } else {
            if_clause_block(r)?
        };
        return Ok((r, (clauses, Some(block))));
    }

    Ok((last_block_end.unwrap_or(rest), (clauses, None)))
}

/// The block of a `with` / `orwith` / `without` / `else` clause: a plain
/// block, or a pointy block. One parameter binds the tested value
/// (`BlockParams::Topic`); with several (`-> $v, $w? { }`) the block is called
/// with that value and its signature binds it (`BlockParams::List`), as
/// rakudo does.
// Cost: O(n), n = length of the block's source.
pub fn topic_clause_block(input: &str) -> PResult<'_, ParsedBlock> {
    let start = input;
    let (rest, params) = if input.starts_with("->") || input.starts_with("<->") {
        let (r, (name, def, _, defs, rw_block, _)) = parse_for_params(input)?;
        // A slurpy parameter comes in the list alone.
        if defs.len() > 1 || (def.is_none() && !defs.is_empty()) {
            let defs = defs
                .into_iter()
                .map(|pd| rw_block_param(pd, rw_block))
                .collect();
            (r, BlockParams::List(defs))
        } else {
            (
                r,
                BlockParams::Topic {
                    name,
                    def: def.map(|pd| Box::new(rw_block_param(pd, rw_block))),
                },
            )
        }
    } else {
        (input, BlockParams::None)
    };
    super::parsed_block::parsed_block(start, rest, params)
}

/// Parse `unless` statement.
pub fn unless_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("unless", input).ok_or_else(|| PError::expected("unless statement"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, condition) = block_condition(rest)?;
    let (rest, _) = ws(rest)?;
    let (rest, then) = if_clause_block(rest)?;
    // `unless` cannot have else/elsif/orwith. rakudo rejects this at COMPILE
    // time with `X::Syntax::UnlessElse`, carrying the offending `keyword`
    // (roast S04-statements/unless.t matches on it). mutsu used to lower it to
    // a runtime `Stmt::Die` whose message merely *spelled* the class, which
    // arrived as a plain `X::AdHoc` — and let the rest of the file compile.
    // The `without` twin already goes through `CompileError::without_else`.
    let (check, _) = ws(rest)?;
    for kw in &["else", "elsif", "orwith"] {
        if keyword(kw, check).is_some() {
            return Err(PError::from_typed(
                crate::ast::compile_error::CompileError::unless_else(kw),
            ));
        }
    }
    let node = Conditional {
        kind: ConditionalKind::Unless,
        condition,
        then,
        clauses: Vec::new(),
        else_block: None,
    };
    let stmt = super::parsed_block::finish(crate::ast::parsed::ParsedStmt::Conditional(node))
        .map_err(|error| PError::fatal(error.message.into_owned()))?;
    Ok((rest, stmt))
}

/// A `<->` pointy block's parameter is `is rw`, also where it says `is copy`
/// (`with $x <-> $y { $y = 7 }` writes `$x`, #20643). Shared by every control
/// statement whose block takes one topic parameter.
// Cost: O(t), t = traits of the parameter.
pub fn rw_block_param(mut pd: ParamDef, rw_block: bool) -> ParamDef {
    if rw_block {
        pd.traits.retain(|t| t != "copy");
        if !pd.traits.iter().any(|t| t == "rw") {
            pd.traits.push("rw".to_string());
        }
    }
    pd
}
