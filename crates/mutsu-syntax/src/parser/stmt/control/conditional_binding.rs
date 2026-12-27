use super::*;

pub(super) fn parse_if_binding_params(input: &str) -> PResult<'_, Option<Vec<ParamDef>>> {
    // `<->` is the read-write pointy block: each parameter is `is rw`
    // (`if $cond.topic <-> $c { $c = ... }`, Spit's `Spit::SAST`).
    let (rest, rw_block) = match input.strip_prefix("<->") {
        Some(rest) => (rest, true),
        None => match input.strip_prefix("->") {
            Some(rest) => (rest, false),
            None => return Ok((input, None)),
        },
    };
    let (rest, _) = ws(rest)?;
    // Zero-parameter pointy block: `if EXPR -> { ... }`
    if rest.is_empty() || rest.starts_with(';') {
        return Err(super::missing_block::missing_block_error(None, rest));
    }
    if rest.starts_with('{') {
        return Ok((rest, Some(Vec::new())));
    }

    let (rest, params) = if let Some(rest) = rest.strip_prefix('(') {
        let (rest, _) = ws(rest)?;
        let (rest, params) = super::super::parse_param_list_pub(rest)?;
        let (rest, _) = ws(rest)?;
        let (rest, _) = parse_char(rest, ')')?;
        // A pointy block has no parenthesised parameter list: `-> (...)` is one
        // parameter with a destructuring sub-signature, the same shape `for` and
        // a bare `-> (...)` lambda record. Reading the parens away turned
        // `-> (:key($k))` into a top-level NAMED parameter and `-> ($a, $b)`
        // into two positionals.
        (
            rest,
            crate::parser::stmt::sub_param::fold_parenthesised_pointy_params(params),
        )
    } else {
        super::super::parse_param_list_pub(rest)
            .map_err(|err| crate::parser::primary::misc::arrow_without_block(input, err))?
    };
    let (rest, _) = ws(rest)?;
    let (rest, _) = if let Some(after_arrow) = rest.strip_prefix("-->") {
        let (rest, _) = super::super::parse_return_type_annotation_pub(after_arrow)?;
        let (rest, _) = ws(rest)?;
        (rest, ())
    } else {
        (rest, ())
    };
    // `if 1 -> $x 5 { }`, `if 1 -> $x`: no block follows.
    if !rest.starts_with('{') {
        return Err(crate::parser::primary::misc::arrow_without_block(
            input,
            PError::expected_at(MISSING_BLOCK, rest),
        ));
    }
    let params = params
        .into_iter()
        .map(|p| super::conditionals::rw_block_param(p, rw_block))
        .collect();
    Ok((rest, Some(params)))
}
