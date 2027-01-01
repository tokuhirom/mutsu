use super::*;
use crate::ast::parsed::{BlockParams, LoopKind, LoopStmt};

/// Parse a single init/step item for a C-style loop header.
/// In loop headers, commas separate statements, so `my $a = 1, my $b = 2`
/// must parse as two separate declarations, not one list assignment.
/// This function parses `my`/`state` declarations of a scalar using
/// `expression()` (not `parse_assign_expr_or_comma()`) for the RHS, preventing
/// comma consumption. An array or a hash takes the whole list, as anywhere.
fn loop_header_item(input: &str) -> PResult<'_, Stmt> {
    let (input, _) = ws(input)?;
    // Try simple my/state scalar declarations with non-comma-consuming RHS.
    // For `loop (my $a = 1, my $b = 2; ...)`, commas must separate
    // declarations, not be part of the assignment value.
    if keyword("my", input).is_some() || keyword("state", input).is_some() {
        let is_state = keyword("state", input).is_some();
        let rest = keyword("my", input)
            .or_else(|| keyword("state", input))
            .unwrap();
        let (rest, _) = ws1(rest)?;
        // Only handle simple scalar declarations (no type constraint).
        // Typed declarations like `my int $i`, and list assignments
        // (`my @s = 1, 2`), fall through to statement().
        let name_input = rest;
        if !rest.starts_with(['@', '%'])
            && let Ok((rest, name)) = crate::parser::stmt::lexical_var_name(rest)
        {
            let marks = crate::ast::var_marks::VarMarks {
                declared_at: crate::parser::stmt::decl::declared_site(name_input, rest),
                ..Default::default()
            };
            // var_name strips the sigil; VarDecl name does not include the sigil
            let (rest, _) = ws(rest)?;
            if rest.starts_with('=') && !rest.starts_with("==") && !rest.starts_with("=>") {
                let rest = &rest[1..];
                let (rest, _) = ws(rest)?;
                let (rest, expr) = crate::parser::expr::expression_no_word_logical(rest)?;
                let (rest, stmt) = crate::parser::stmt::word_logical_split::wrap_declaration_tail(
                    rest,
                    Stmt::VarDecl {
                        marks,
                        anonymous: false,
                        name,
                        expr,
                        type_constraint: None,
                        is_state,
                        is_our: false,
                        is_dynamic: false,
                        is_export: false,
                        export_tags: Vec::new(),
                        custom_traits: Vec::new(),
                        has_initializer: true,
                        constant: None,
                        bind: None,
                        where_constraint: None,
                    },
                )?;
                return crate::parser::stmt::modifier::with_feed(rest, stmt);
            }
            // `my $x := 5`, `state $x++`: the declaration is an operand, read
            // by the expression parser (#23182).
            if !rest.starts_with([',', ';', ')']) {
                let (rest, expr) = loop_item_expr(input)?;
                return Ok((
                    rest,
                    match expr {
                        Expr::DoStmt(decl) if matches!(*decl, Stmt::VarDecl { .. }) => *decl,
                        other => Stmt::Expr(other),
                    },
                ));
            }
            return Ok((
                rest,
                Stmt::VarDecl {
                    marks,
                    anonymous: false,
                    name,
                    expr: Expr::Literal(crate::ast::Literal::NIL),
                    type_constraint: None,
                    is_state,
                    is_our: false,
                    is_dynamic: false,
                    is_export: false,
                    export_tags: Vec::new(),
                    custom_traits: Vec::new(),
                    has_initializer: false,
                    constant: None,
                    bind: None,
                    where_constraint: None,
                },
            ));
        }
        // Typed or complex declaration (e.g., my int $i = 0) — fall through
        // to statement() which handles the full my_decl grammar.
        return statement(input);
    }
    // Fall back to expression statement (also non-comma-consuming)
    let (rest, expr) = loop_item_expr(input)?;
    Ok((rest, Stmt::Expr(expr)))
}

/// One comma-separated expression of a C-style loop header, a binding
/// (`$x := 2`) included.
// Cost: that of the expression, twice for a binding.
fn loop_item_expr(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = expression(input)?;
    let (tail, _) = ws(rest)?;
    if tail.starts_with(":=") || tail.starts_with("::=") {
        return crate::parser::stmt::assign::try_parse_assign_expr(input);
    }
    Ok((rest, expr))
}

/// The slice from just after an opening `(` (`loop (`) up to (excluding) the matching `)`,
/// honoring nested brackets and quotes, or None if unbalanced.
pub(in crate::parser::stmt) fn bracketed_content(after_open_paren: &str) -> Option<&str> {
    let bytes = after_open_paren.as_bytes();
    let mut depth = 0i32;
    let mut quote: Option<u8> = None;
    let mut i = 0;
    while i < bytes.len() {
        let c = bytes[i];
        if let Some(q) = quote {
            if c == b'\\' {
                i += 2;
                continue;
            }
            if c == q {
                quote = None;
            }
        } else {
            match c {
                b'\'' | b'"' => quote = Some(c),
                b'(' | b'[' | b'{' => depth += 1,
                b']' | b'}' => depth -= 1,
                b')' => {
                    if depth == 0 {
                        return Some(&after_open_paren[..i]);
                    }
                    depth -= 1;
                }
                _ => {}
            }
        }
        i += 1;
    }
    None
}

/// The offsets of the top-level `;` in a C-style loop spec (respecting nested
/// brackets/quotes). A valid spec has exactly 2.
fn loop_spec_semicolons(spec: &str) -> Vec<usize> {
    let bytes = spec.as_bytes();
    let mut depth = 0i32;
    let mut quote: Option<u8> = None;
    let mut semis = Vec::new();
    let mut i = 0;
    while i < bytes.len() {
        let c = bytes[i];
        if let Some(q) = quote {
            if c == b'\\' {
                i += 2;
                continue;
            }
            if c == q {
                quote = None;
            }
        } else {
            match c {
                b'\'' | b'"' => quote = Some(c),
                b'(' | b'[' | b'{' => depth += 1,
                b')' | b']' | b'}' => depth -= 1,
                b';' if depth == 0 => semis.push(i),
                _ => {}
            }
        }
        i += 1;
    }
    semis
}

/// Validate a C-style loop spec: exactly 3 semicolon-separated expressions.
/// Returns an X::Syntax::Malformed error (with the right `what`) otherwise.
/// `spec` is what `rest` starts with.
fn check_loop_spec(spec: &str, rest: &str) -> Option<PError> {
    let semicolons = loop_spec_semicolons(spec);
    if semicolons.len() == 2 {
        return None;
    }
    // Behind the third expression, or else ahead of the `)`.
    let (got, at) = match semicolons.get(2) {
        Some(&third) => (" but got more".to_string(), spec[..third].trim_end().len()),
        None if spec.trim().is_empty() => (String::new(), spec.len()),
        None => (format!(" but got {}", semicolons.len() + 1), spec.len()),
    };
    let what = format!("loop spec (expected 3 semicolon-separated expressions{got})");
    Some(PError::malformed(&what, &rest[at..]))
}

/// Parse C-style `loop` or infinite loop.
pub fn loop_stmt(input: &str) -> PResult<'_, Stmt> {
    let after_kw = keyword("loop", input).ok_or_else(|| PError::expected("loop statement"))?;
    let (rest, _) = ws(after_kw)?;
    // Whitespace between `loop` and `(` marks a real C-style loop spec; `loop(`
    // with no space is a keyword-as-function mistake handled elsewhere, so the
    // spec validation below must NOT preempt it.
    let had_space_before_paren = rest.len() < after_kw.len();
    if rest.starts_with('(') {
        let (rest, _) = parse_char(rest, '(')?;
        // Reject a malformed loop spec (not exactly 3 `;`-separated expressions)
        // with a typed X::Syntax::Malformed before the lenient parse below.
        if had_space_before_paren
            && let Some(spec) = bracketed_content(rest)
            && let Some(err) = check_loop_spec(spec, rest)
        {
            return Err(err);
        }
        // What ends an expression of the spec, or else rakudo's complaint.
        let ended = |rest: &str, close: char| {
            let (after, _) = ws(rest)?;
            if had_space_before_paren && !after.starts_with([close, '{']) {
                return Err(PError::malformed("loop spec", rest));
            }
            Ok(())
        };
        let (rest, _) = ws(rest)?;
        // init: may be comma-separated list of statements
        let (rest, init) = if let Some(rest_after_semi) = rest.strip_prefix(';') {
            (rest_after_semi, None)
        } else {
            let (mut r, first) = loop_header_item(rest)?;
            let mut stmts = vec![first];
            loop {
                let end = r;
                let (r2, _) = ws(r)?;
                if let Some(r2_after_comma) = r2.strip_prefix(',') {
                    let (r2, _) = ws(r2_after_comma)?;
                    let (r2, s) = loop_header_item(r2)?;
                    stmts.push(s);
                    r = r2;
                } else {
                    ended(end, ';')?;
                    r = r2;
                    break;
                }
            }
            if stmts.len() == 1 {
                (r, Some(Box::new(stmts.into_iter().next().unwrap())))
            } else {
                (
                    r,
                    Some(Box::new(super::parsed_block::finish_total(
                        crate::ast::parsed::ParsedStmt::CommaDecls(stmts),
                    ))),
                )
            }
        };
        let (rest, _) = ws(rest)?;
        // When init was parsed by loop_header_item, the semicolon separating
        // init from cond is not yet consumed. Consume it now.
        // When init is None, the semicolon was already consumed by strip_prefix(';').
        let rest = if init.is_some() {
            if let Some(r) = rest.strip_prefix(';') {
                r
            } else {
                rest
            }
        } else {
            rest
        };
        let (rest, _) = ws(rest)?;
        // cond
        let (rest, cond) = if let Some(rest) = rest.strip_prefix(';') {
            (rest, None)
        } else {
            let (r, e) = expression(rest)?;
            ended(r, ';')?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ';')?;
            (r, Some(e))
        };
        let (rest, _) = ws(rest)?;
        // step: may be comma-separated list of expressions
        let (rest, step) = if rest.starts_with(')') {
            (rest, None)
        } else {
            let (mut r, first) = loop_item_expr(rest)?;
            let mut exprs = vec![first];
            loop {
                let end = r;
                let (r2, _) = ws(r)?;
                if let Some(r2_after_comma) = r2.strip_prefix(',') {
                    let (r2, _) = ws(r2_after_comma)?;
                    let (r2, e) = loop_item_expr(r2)?;
                    exprs.push(e);
                    r = r2;
                } else {
                    ended(end, ')')?;
                    r = r2;
                    break;
                }
            }
            if exprs.len() == 1 {
                (r, Some(exprs.into_iter().next().unwrap()))
            } else {
                // Wrap multiple step expressions in a DoBlock
                let stmts: Vec<Stmt> = exprs.into_iter().map(Stmt::Expr).collect();
                (
                    r,
                    Some(Expr::spelled(Expr::desugar_block(stmts), || {
                        crate::ast::spelled::Spelling::LoopStepComma
                    })),
                )
            }
        };
        let (rest, _) = ws(rest)?;
        let (rest, _) = parse_char(rest, ')')?;
        let (rest, _) = ws(rest)?;
        let (rest, block) = super::parsed_block::parsed_block(rest, rest, BlockParams::None)?;
        let stmt = finish_loop(LoopKind::Loop, init, cond, step, block)?;
        return Ok((rest, stmt));
    }
    // Infinite loop
    let (rest, _) = ws(rest)?;
    let (rest, block) = super::parsed_block::parsed_block(rest, rest, BlockParams::None)?;
    // `loop {} while COND` on the SAME line is a syntax error — a block-ending
    // statement takes no `while`/`until` modifier (use `repeat while` instead).
    // But a `while`/`until` on a NEW line begins a separate `while`-loop
    // statement (`loop { } \n while $x { ... }`, Algorithm::Diff), so only error
    // when no statement-ending newline separates the `}` from the keyword.
    let (check, _) = ws(rest)?;
    let inter_ws = &rest[..rest.len() - check.len()];
    if !inter_ws.contains(crate::parser::stmt::statement_boundary::LINE_ENDS)
        && (keyword("while", check).is_some() || keyword("until", check).is_some())
    {
        return Err(crate::parser::stmt::statement_boundary::missing_block_separator(rest));
    }
    let stmt = finish_loop(LoopKind::Loop, None, None, None, block)?;
    Ok((rest, stmt))
}

/// The statement a `loop` / `repeat` the parser built becomes (see
/// `parsed_block::finish`).
// Cost: O(n), n = size of the loop.
fn finish_loop(
    kind: LoopKind,
    init: Option<Box<Stmt>>,
    condition: Option<Expr>,
    step: Option<Expr>,
    block: crate::ast::parsed::ParsedBlock,
) -> Result<Stmt, PError> {
    super::parsed_block::finish(crate::ast::parsed::ParsedStmt::Loop(LoopStmt {
        kind,
        init,
        condition,
        step,
        block,
        label: None,
        bare_term: false,
    }))
    .map_err(PError::from_runtime)
}

/// A placeholder in the body of a `repeat` whose parameter `name` is written
/// out (ADR-0048 D5).
// Cost: O(n), n = size of the body.
fn refuse_placeholder(body: &[Stmt], name: &str) -> Result<(), PError> {
    let written = ParamDef::plain_positional(name);
    match crate::parser::stmt::sub::placeholder_overrides_pointy_error(
        body,
        std::slice::from_ref(&written),
    ) {
        Some(err) => Err(err),
        None => Ok(()),
    }
}

/// `repeat while COND -> $p { }` / `repeat until COND { }`: the loop with its
/// condition first.
// Cost: O(n), n = length of the loop's source.
fn repeat_condition_first(r: &str, until: bool) -> PResult<'_, Stmt> {
    let (r, _) = ws1(r)?;
    let (r, cond) = block_condition(r)?;
    let (r, _) = ws(r)?;
    let start = r;
    let (r, (param, param_def, params, params_def, _rw_block, _explicit_zero)) =
        parse_for_params(r)?;
    let (r, _) = ws(r)?;
    let (r, mut block) = super::parsed_block::parsed_block(start, r, BlockParams::None)?;
    let (r, _) = ws(r)?;
    let (r, _) = opt_char(r, ';');
    let several = params_def.len() > 1;
    let repeat_param = param.or_else(|| params.into_iter().next());
    if several {
        block.params = BlockParams::List(params_def);
    } else if let Some(name) = repeat_param {
        refuse_placeholder(&block.body, &name)?;
        block.params = BlockParams::Topic {
            def: Some(Box::new(
                param_def
                    .or_else(|| params_def.into_iter().next())
                    .unwrap_or_else(|| ParamDef::plain_positional(&name)),
            )),
            name: Some(name),
        };
    } else {
        // The block starts at its brace when no `->` was written.
        block.span = block.blockoid;
    }
    let kind = if until {
        LoopKind::RepeatUntil
    } else {
        LoopKind::RepeatWhile
    };
    let stmt = finish_loop(kind, None, Some(cond), None, block)?;
    Ok((r, stmt))
}

/// Parse `repeat while/until` loop.
pub fn repeat_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("repeat", input).ok_or_else(|| PError::expected("repeat statement"))?;
    let (rest, _) = ws(rest)?;

    // repeat while/until COND { BODY }
    if let Some(r) = keyword("while", rest) {
        return repeat_condition_first(r, false);
    }
    if let Some(r) = keyword("until", rest) {
        return repeat_condition_first(r, true);
    }

    // repeat { BODY } while/until COND, also with a pointy block
    // (`repeat -> $x { } until COND`, #22962).
    let start = rest;
    let (rest, (param, param_def, params, params_def, _rw_block, _explicit_zero)) =
        parse_for_params(rest)?;
    let (rest, _) = ws(rest)?;
    let (rest, mut block) = super::parsed_block::parsed_block(start, rest, BlockParams::None)?;
    if let Some(name) = param.or_else(|| params.into_iter().next()) {
        refuse_placeholder(&block.body, &name)?;
        block.params = BlockParams::Topic {
            def: Some(Box::new(
                param_def
                    .or_else(|| params_def.into_iter().next())
                    .unwrap_or_else(|| ParamDef::plain_positional(&name)),
            )),
            name: Some(name),
        };
    } else {
        block.span = block.blockoid;
    }
    let after_block = rest;
    let (rest, _) = ws(rest)?;
    for (word, kind) in [
        ("while", LoopKind::RepeatWhile),
        ("until", LoopKind::RepeatUntil),
    ] {
        if let Some(r) = keyword(word, rest) {
            let (r, _) = ws1(r)?;
            let (r, cond) = condition_expr(r)?;
            let (r, _) = ws(r)?;
            // The condition ends the statement: no pointy block takes it.
            if r.starts_with("->") || r.starts_with("<->") {
                return Err(PError::fatal_at(
                    "Unexpected block in infix position (missing statement control word before the expression? Or did you forget a semi-colon?)".to_string(),
                    r,
                ));
            }
            let (r, _) = opt_char(r, ';');
            let stmt = finish_loop(kind, None, Some(cond), None, block)?;
            return Ok((r, stmt));
        }
    }
    // rakudo's own wording, `Missing "while" or "until"` — which is also what
    // makes the exception's `.what` attribute derivable (see
    // `RuntimeError::exception_value_with_backtrace`).
    Err(PError::fatal_at(
        "X::Syntax::Missing: Missing \"while\" or \"until\"".to_string(),
        after_block,
    ))
}
