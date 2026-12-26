use super::*;

/// `react { ... }` alone: a term, whatever operator or modifier follows it.
// Cost: O(n), n = length of the block.
pub fn react_block(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("react", input).ok_or_else(|| PError::expected("react block"))?;
    let (rest, _) = ws(rest)?;
    let (rest, body) = block(rest)?;
    Ok((
        rest,
        Stmt::React {
            body,
            blorst: false,
        },
    ))
}

/// Parse `react` block.
/// Supports both `react { ... }` and `react whenever ... { ... }` (shorthand).
pub fn react_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("react", input).ok_or_else(|| PError::expected("react block"))?;
    // `react(1)` calls a routine named `react`.
    if rest.starts_with('(') {
        return Err(PError::expected("react block"));
    }
    let (rest, _) = ws(rest)?;
    // Try `react whenever ...` shorthand first
    if let Ok((rest2, whenever)) = whenever_stmt(rest) {
        return Ok((
            rest2,
            Stmt::React {
                body: vec![whenever],
                blorst: true,
            },
        ));
    }
    // `react { ... }` block form.
    if let Ok((rest, body)) = block(rest) {
        if crate::parser::stmt::simple::block_is_operand(rest) {
            return Err(PError::expected("statement (react is an infix operand)"));
        }
        // `react { 1 } for 1` (#22962).
        return crate::parser::stmt::same_line_modifier(
            rest,
            Stmt::React {
                body,
                blorst: false,
            },
        );
    }
    // `react STATEMENT` blorst form (e.g. `react foo`). A `react` takes a
    // block-or-statement; when it's a bare statement, parse a single expression
    // as the body. This is mainly needed so that programs like
    // `sub foo { whenever ... }; react foo` parse at all — the actual
    // "whenever outside react/supply scope" compile error is diagnosed by the
    // post-parse whenever-scope check, matching rakudo.
    let operand_start = rest;
    let (rest, expr) = expression(rest)?;
    // A same-line modifier is part of the statement (`react foo if $c`),
    // as for every statement prefix (#18801).
    let (rest, stmt) =
        crate::parser::stmt::modifier::prefix_operand_statement(operand_start, rest, expr)?;
    Ok((
        rest,
        Stmt::React {
            body: vec![stmt.unwrap_or_else(Stmt::Expr)],
            blorst: true,
        },
    ))
}

/// Parse `whenever` block.
pub fn whenever_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("whenever", input).ok_or_else(|| PError::expected("whenever block"))?;
    let (rest, _) = ws1(rest)?;
    // `whenever 1, 2 { }` taps the list (#22962).
    let (rest, supply) = block_header(rest, parse_comma_or_expr)?;
    let (rest, _) = ws(rest)?;
    // A pointy block (`-> $x`, `-> Int $x`, `-> \row`, `-> ($cmd, $arg?)`,
    // `-> $a, $b`, ...) is parsed by the ordinary pointy-block parser, so a
    // `whenever` accepts every signature a `.tap(-> ... { })` block does.
    // A hand-rolled single-parameter parser here used to reject anything
    // else (a sub-signature like Temp::Path's `-> ($_, $path?)`), and the
    // statement then fragmented into a bare `whenever` word + a standalone
    // pointy block, tripping the out-of-scope-`whenever` check.
    if rest.starts_with("->") || rest.starts_with("<->") {
        let (rest, lambda) = crate::parser::primary::arrow_lambda_pub(rest)?;
        let (params, param_defs, body) = match lambda {
            Expr::Lambda {
                param,
                body,
                param_sigilless,
                ..
            } => {
                // A sigilless parameter (`-> \row`) is a term: the body spells it
                // as a bare word, so its signature is kept (it is empty for a
                // plain `-> $x`) and the routine binder reads it from its slot
                // like a `sub f(\row)` parameter (#11898).
                let param_defs = if param_sigilless && !param.is_empty() {
                    vec![crate::ast::ParamDef::sigilless_term(&param)]
                } else {
                    Vec::new()
                };
                (vec![param], param_defs, body)
            }
            Expr::AnonSubParams {
                params,
                param_defs,
                body,
                ..
            } => (params, param_defs, body),
            _ => return Err(PError::expected("whenever pointy block")),
        };
        return Ok((
            rest,
            Stmt::Whenever {
                supply,
                params,
                param_defs,
                body,
            },
        ));
    }
    let (rest, _) = ws(rest)?;
    let (rest, body) = block(rest)?;
    Ok((
        rest,
        Stmt::Whenever {
            supply,
            params: Vec::new(),
            param_defs: Vec::new(),
            body,
        },
    ))
}
