use super::*;

/// Parse `given`/`when`/`default`.
pub fn given_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("given", input).ok_or_else(|| PError::expected("given statement"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, topic) = block_header(rest, parse_comma_or_expr)?;
    let (rest, _) = ws(rest)?;
    // Check for pointy block: given EXPR -> $param { ... }
    let start = rest;
    let (rest, params) = pointy_topic_params(rest)?;
    let (rest, block) = super::parsed_block::parsed_block(start, rest, params)?;
    let stmt = super::parsed_block::finish(crate::ast::parsed::ParsedStmt::Given { topic, block })
        .map_err(PError::from_runtime)?;
    Ok((rest, stmt))
}

/// The `-> $param` / `<-> $param` of a topic block (`given EXPR -> $v { }`,
/// `when EXPR -> $v { }`), or no parameters.
fn pointy_topic_params(rest: &str) -> PResult<'_, crate::ast::parsed::BlockParams> {
    // `<->` makes the parameter `is rw` (#20643).
    let (rw_block, arrow) = match rest.strip_prefix("<->") {
        Some(r) => (true, Some(r)),
        None => (false, rest.strip_prefix("->")),
    };
    let Some(r) = arrow else {
        return Ok((rest, crate::ast::parsed::BlockParams::None));
    };
    let (r, _) = ws(r)?;
    // `given 1 -> { }`: no parameters, so the call with the topic dies at run
    // time, as on rakudo (#22962).
    if r.starts_with('{') {
        return Ok((r, crate::ast::parsed::BlockParams::List(Vec::new())));
    }
    let signature = r;
    let (r, pd) = parse_pointy_param(r)?;
    crate::parser::stmt::sub::validate_pointy_params(
        std::slice::from_ref(&pd),
        crate::parser::stmt::sub::signature_place::after_arrow(signature),
    )?;
    let pd = super::conditionals::rw_block_param(pd, rw_block);
    let (r, _) = ws(r)?;
    // `given 1 -> $x, $y? { }`: the block is called with the topic alone, so
    // the later parameters are optional ones (rakudo binds them at run time).
    if r.starts_with(',') {
        let (r, (_, _, _, defs, _, _)) = super::parse_for_params(rest)?;
        let defs = defs
            .into_iter()
            .map(|pd| super::conditionals::rw_block_param(pd, rw_block))
            .collect();
        let (r, _) = ws(r)?;
        return Ok((r, crate::ast::parsed::BlockParams::List(defs)));
    }
    // `given 1 -> $x --> Int { }`: rakudo does not hold the block to it.
    let r = match r.strip_prefix("-->") {
        Some(after) => {
            let (after, _) = super::super::parse_return_type_annotation_pub(after)?;
            ws(after)?.0
        }
        None => r,
    };
    let params = crate::ast::parsed::BlockParams::Topic {
        name: Some(pd.name.clone()),
        def: Some(Box::new(pd)),
    };
    Ok((r, params))
}

pub fn when_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("when", input).ok_or_else(|| PError::expected("when statement"))?;
    let (rest, _) = ws1(rest)?;
    // A `when` matcher is a full comma expression. This is the same parsing
    // rule used by `if` conditions, and is required for element-wise
    // smartmatching of list topics (`when * == 1, * { ... }`).
    let (rest, cond) = super::conditionals::conditional_expr(rest)?;
    let (rest, _) = ws(rest)?;
    // `when Int -> $v { }`: rakudo calls a pointy `when` block with no
    // arguments, so a required parameter fails to bind at run time ("Too few
    // positionals passed"). The block is that pointy block, called.
    let (rest, block) = if rest.starts_with("->") || rest.starts_with("<->") {
        let start = rest;
        let (rest, pointy) = crate::parser::primary::primary(start)?;
        let body = vec![Stmt::Expr(Expr::CallOn {
            target: Box::new(pointy),
            args: Vec::new(),
        })];
        let spans = super::parsed_block::block_spans(start, start, rest, &body);
        let block = crate::ast::parsed::ParsedBlock {
            span: spans.span,
            list: spans.list,
            blockoid: spans.blockoid,
            params: crate::ast::parsed::BlockParams::None,
            body,
        };
        (rest, block)
    } else {
        super::parsed_block::parsed_block(rest, rest, crate::ast::parsed::BlockParams::None)?
    };
    let stmt = super::parsed_block::finish(crate::ast::parsed::ParsedStmt::When {
        condition: cond,
        block,
    })
    .map_err(PError::from_runtime)?;
    Ok((rest, stmt))
}

pub fn default_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("default", input).ok_or_else(|| PError::expected("default statement"))?;
    let (rest, _) = ws(rest)?;
    let (rest, block) =
        super::parsed_block::parsed_block(rest, rest, crate::ast::parsed::BlockParams::None)?;
    let stmt = super::parsed_block::finish(crate::ast::parsed::ParsedStmt::Default(block))
        .map_err(PError::from_runtime)?;
    Ok((rest, stmt))
}
