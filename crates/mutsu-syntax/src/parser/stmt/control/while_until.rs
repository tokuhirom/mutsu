use super::*;

/// Parse a while clause, retaining its written signature.
pub fn while_stmt(input: &str) -> PResult<'_, Stmt> {
    parse_loop(input, false, None)
}

/// Parse an until clause, retaining its written signature.
pub fn until_stmt(input: &str) -> PResult<'_, Stmt> {
    parse_loop(input, true, None)
}

pub(super) fn parse_loop(input: &str, is_until: bool, label: Option<String>) -> PResult<'_, Stmt> {
    let rest = keyword(if is_until { "until" } else { "while" }, input)
        .ok_or_else(|| PError::expected("while/until statement"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, cond) = condition_expr(rest)?;
    let (rest, _) = ws(rest)?;
    let start = rest;
    let (rest, params) = if rest.starts_with("->") || rest.starts_with("<->") {
        let (rest, (name, def, params, defs, rw_block, _)) = parse_for_params(rest)?;
        let (rest, _) = ws(rest)?;
        // `while COND -> $a, $b? { }`: the block is called with the
        // condition alone, so the later parameters are optional ones.
        if !params.is_empty() {
            let defs = defs
                .into_iter()
                .map(|pd| super::conditionals::rw_block_param(pd, rw_block))
                .collect();
            let params = crate::ast::parsed::BlockParams::List(defs);
            let (rest, block) = super::parsed_block::parsed_block(start, rest, params)?;
            return finish_loop(rest, cond, block, is_until, label);
        }
        let params = crate::ast::parsed::BlockParams::Topic {
            name,
            def: def.map(|pd| Box::new(super::conditionals::rw_block_param(pd, rw_block))),
        };
        (rest, params)
    } else {
        (rest, crate::ast::parsed::BlockParams::None)
    };
    let (rest, block) = super::parsed_block::parsed_block(start, rest, params)?;
    finish_loop(rest, cond, block, is_until, label)
}

fn finish_loop(
    rest: &str,
    cond: Expr,
    block: crate::ast::parsed::ParsedBlock,
    is_until: bool,
    label: Option<String>,
) -> PResult<'_, Stmt> {
    if block.is_pointy()
        && let Some(err) =
            crate::parser::stmt::sub::placeholder_overrides_signature_error(&block.body, &[])
    {
        return Err(err);
    }
    let node = crate::ast::parsed::ParsedStmt::WhileLoop(crate::ast::parsed::WhileLoop {
        until: is_until,
        condition: cond,
        block,
        label,
        bare_term: false,
    });
    let clause = super::parsed_block::finish(node)
        .map_err(|error| PError::fatal(error.message.into_owned()))?;
    Ok((rest, clause))
}
