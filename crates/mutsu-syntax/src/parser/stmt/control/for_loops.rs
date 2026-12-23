use super::*;

/// Reject `foreach` with X::Obsolete error (Perl 5 remnant).
pub fn foreach_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest =
        keyword("foreach", input).ok_or_else(|| PError::expected("foreach (obsolete) check"))?;
    // If followed by ' or - and then a letter, it's actually an identifier
    // like `foreach'rest` or `foreach-bar`, not the obsolete keyword.
    if let Some(rest2) = rest.strip_prefix('\'').or_else(|| rest.strip_prefix('-'))
        && rest2.starts_with(|c: char| c.is_alphabetic() || c == '_')
    {
        return Err(PError::expected("foreach (obsolete) check"));
    }
    // `foreach(...)` or `foreach;` with no intervening whitespace could be a
    // call of a user-defined `sub foreach {}` (see #2440). The obsolete loop
    // form always has whitespace before its term (`foreach (1..10) { }`,
    // `foreach @x { }`), so only bail when `(`/`;` follow immediately.
    if rest.starts_with('(') || rest.starts_with(';') || rest.trim_start().is_empty() {
        return Err(PError::expected("foreach (obsolete) check"));
    }
    Err(PError::obsolete("'foreach'", "'for'"))
}

/// Given input starting at `(`, return true if its matching `)` group contains
/// a top-level `;` (the C-style `for (init; test; incr)` obsolete form).
fn paren_has_toplevel_semicolon(input: &str) -> bool {
    let mut depth = 0i32;
    let mut in_single_quote = false;
    let mut in_double_quote = false;
    let mut chars = input.chars().peekable();
    while let Some(c) = chars.next() {
        if in_single_quote {
            match c {
                '\'' => in_single_quote = false,
                '\\' => {
                    chars.next();
                }
                _ => {}
            }
            continue;
        }
        if in_double_quote {
            match c {
                '"' => in_double_quote = false,
                '\\' => {
                    chars.next();
                }
                _ => {}
            }
            continue;
        }
        match c {
            '\'' => in_single_quote = true,
            '"' => in_double_quote = true,
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => {
                depth -= 1;
                if depth == 0 {
                    return false;
                }
            }
            ';' if depth == 1 => return true,
            // Skip a `#` line comment: a `;` inside one is prose, not a
            // C-style separator (`for (1, # has no ;\n 2) {}` — Text::CSV's
            // t/80_diag.t annotates its fragment-spec list this way).
            '#' => {
                for c2 in chars.by_ref() {
                    if c2 == '\n' {
                        break;
                    }
                }
            }
            // Skip a backslash-escaped char so an escaped delimiter is ignored.
            '\\' => {
                chars.next();
            }
            _ => {}
        }
    }
    false
}

/// Whether `input` (starting at `(`) is the obsolete C-style header
/// `( EXPR? ; EXPR? ; EXPR? )`, checked with the real expression parser as
/// rakudo's `statement_control:sym<for>` lookahead does. The character scan
/// [`paren_has_toplevel_semicolon`] only pre-filters: it does not know every
/// quoting construct (a `#` inside `q<[...]#>` read as a comment and ran it
/// into the loop body's `;`s), and `for (1; 2) { }` -- one `;` -- is a
/// valid semicolon list, not a C-style loop.
// Cost: O(n), n = length of the parenthesized header.
fn is_c_style_for_header(input: &str) -> bool {
    let Some(mut rest) = input.strip_prefix('(') else {
        return false;
    };
    for part in 0..3 {
        let Ok((r, _)) = ws(rest) else {
            return false;
        };
        let r = match expression(r) {
            Ok((r, _)) => r,
            Err(_) => r,
        };
        let Ok((r, _)) = ws(r) else {
            return false;
        };
        if part == 2 {
            return r.starts_with(')');
        }
        match r.strip_prefix(';') {
            Some(r) => rest = r,
            None => return false,
        }
    }
    false
}

pub fn for_stmt(input: &str) -> PResult<'_, Stmt> {
    for_stmt_with_mode(input, crate::ast::ForMode::Normal)
}

/// Parse `race for ...` statement prefix.
pub fn race_for_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("race", input).ok_or_else(|| PError::expected("race for statement"))?;
    let (rest, _) = ws1(rest)?;
    race_for_body(rest)
}

/// Parse `hyper for ...` statement prefix.
pub fn hyper_for_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("hyper", input).ok_or_else(|| PError::expected("hyper for statement"))?;
    let (rest, _) = ws1(rest)?;
    hyper_for_body(rest)
}

/// Parse `for ...` with Hyper mode (input starts at `for`, not `hyper`).
pub fn hyper_for_body(input: &str) -> PResult<'_, Stmt> {
    for_stmt_with_mode(input, crate::ast::ForMode::Hyper)
}

/// Parse `for ...` with Race mode (input starts at `for`, not `race`).
pub fn race_for_body(input: &str) -> PResult<'_, Stmt> {
    for_stmt_with_mode(input, crate::ast::ForMode::Race)
}

/// Parse `for ...` with Lazy mode (input starts at `for`, not `lazy`).
pub fn lazy_for_body(input: &str) -> PResult<'_, Stmt> {
    for_stmt_with_mode(input, crate::ast::ForMode::Lazy)
}

/// Scan for `<->` (rw pointy block) in the input, returning its byte offset.
/// This must handle nesting to avoid matching inside strings, brackets, etc.
fn find_rw_pointy_block(input: &str) -> Option<usize> {
    let bytes = input.as_bytes();
    let mut depth_paren = 0i32;
    let mut depth_bracket = 0i32;
    let depth_angle = 0i32;
    let mut in_single_quote = false;
    let mut in_double_quote = false;
    let mut i = 0;
    while i < bytes.len() {
        let b = bytes[i];
        if in_single_quote {
            if b == b'\'' {
                in_single_quote = false;
            } else if b == b'\\' {
                i += 1; // skip escaped char
            }
            i += 1;
            continue;
        }
        if in_double_quote {
            if b == b'"' {
                in_double_quote = false;
            } else if b == b'\\' {
                i += 1;
            }
            i += 1;
            continue;
        }
        match b {
            b'\'' => in_single_quote = true,
            b'"' => in_double_quote = true,
            b'(' => depth_paren += 1,
            b')' => depth_paren -= 1,
            b'[' => depth_bracket += 1,
            b']' => depth_bracket -= 1,
            b'{' if depth_paren == 0 && depth_bracket == 0 && depth_angle == 0 => {
                // Start of block — stop scanning
                return None;
            }
            // Check for `<->`
            b'<' if depth_paren == 0
                && depth_bracket == 0
                && depth_angle == 0
                && i + 2 < bytes.len()
                && bytes[i + 1] == b'-'
                && bytes[i + 2] == b'>' =>
            {
                return Some(i);
            }
            _ => {}
        }
        i += 1;
    }
    None
}

fn for_stmt_with_mode(input: &str, mode: crate::ast::ForMode) -> PResult<'_, Stmt> {
    let rest = keyword("for", input).ok_or_else(|| PError::expected("for statement"))?;
    let (rest, _) = ws1(rest)?;
    // Perl 5 `for my $x (LIST) { }` foreach syntax.
    if looks_like_p5_foreach(rest) {
        return Err(p5_foreach_error());
    }
    // C-style `for (init; test; incr) { }` is obsolete — Raku uses `loop`.
    // Detected by a top-level `;` inside the parenthesized iterable.
    if rest.starts_with('(') && paren_has_toplevel_semicolon(rest) && is_c_style_for_header(rest) {
        return Err(PError::obsolete(
            "C-style \"for (;;)\" loop",
            "\"loop (;;)\"",
        ));
    }
    // Try to detect `<->` (rw pointy block) before the expression parser
    // consumes the `<` as a comparison operator.
    //
    // `iterable_gobbled_block`: a block term was parsed inside the iterable —
    // the block-term parsers record where the last one ended
    // (`parser::stmt_ending_brace`), rakudo's `$*BORG<block>`.
    let gobbled =
        |from: &str, to: &str| crate::parser::stmt_ending_brace::block_term_within(from, to);
    let (rest, iterable, rw_detected, iterable_gobbled_block) =
        // At the start, `<->` opens a block that is the list itself.
        if let Some(rw_pos) = find_rw_pointy_block(rest).filter(|pos| *pos > 0) {
            let expr_part = &rest[..rw_pos];
            let (after_expr, iterable) = header_expr(expr_part, parse_comma_or_expr)?;
            let (leftover, _) = ws(after_expr)?;
            if leftover.is_empty() {
                let gobbled = gobbled(expr_part, after_expr);
                (&rest[rw_pos..], iterable, true, gobbled)
            } else {
                // Expression didn't consume everything before `<->`, fall back
                let (r, iterable) = header_expr(rest, parse_comma_or_expr)?;
                (r, iterable, false, gobbled(rest, r))
            }
        } else {
            let (r, iterable) = header_expr(rest, parse_comma_or_expr)?;
            (r, iterable, false, gobbled(rest, r))
        };
    let (rest, _) = ws(rest)?;
    let block_start = rest;
    let (rest, (param, param_def, params, params_def, rw_block, explicit_zero_params)) =
        parse_for_params(rest)?;
    let rw_block = rw_block || rw_detected;
    let (rest, _) = ws(rest)?;
    // A `for` loop always requires a brace block. Having parsed the iterable and
    // any pointy parameters, if no `{` follows then the block is missing
    // (`for 1, 2` → X::Syntax::Missing, what => 'block'). Fail fatally so the
    // statement dispatcher does not fall back to reparsing `for` as a term.
    if !rest.starts_with('{') {
        let panic = crate::ast::compile_error::CompileError::make_exception(
            "X::Syntax::Missing",
            &[
                (
                    "what",
                    crate::ast::compile_error::ErrAttr::str("block".to_string()),
                ),
                (
                    "message",
                    crate::ast::compile_error::ErrAttr::str("Missing block".to_string()),
                ),
            ],
        );
        // When the iterable expression parsed a block term (e.g.
        // `for 1, 2, 3, { say 3 }`), the block was gobbled by the comma list, so
        // raku reports an additional X::Syntax::BlockGobbled sorrow alongside the
        // X::Syntax::Missing panic, bundled in an X::Comp::Group.
        if iterable_gobbled_block {
            let sorrow = crate::ast::compile_error::CompileError::make_exception(
                "X::Syntax::BlockGobbled",
                &[(
                    "message",
                    crate::ast::compile_error::ErrAttr::str(
                        "Expression needs parens to avoid gobbling block".to_string(),
                    ),
                )],
            );
            let group = crate::ast::compile_error::CompileError::make_comp_group(
                "Expression needs parens to avoid gobbling block\nMissing block (apparently claimed by expression)".to_string(),
                Some(panic),
                vec![sorrow],
                vec![],
            );
            return Err(PError::fatal_with_exception(
                "X::Comp::Group: Missing block".to_string(),
                Box::new(group),
            ));
        }
        return Err(PError::fatal_with_exception(
            "X::Syntax::Missing: Missing block".to_string(),
            Box::new(panic),
        ));
    }
    // Collect &-sigil parameter names so they can be registered as user subs
    // inside the block scope — this prevents `m()` from being misread as `m//`
    // (a regex match) when `m` is bound via `-> &m { m() }`.
    // Also collect sigilless `\name` params (stored with a leading `\`) so they
    // can be registered as term symbols, shadowing any outer `&name` sub — keeps
    // `my &mapper = {...}; for ... -> \mapper { mapper.WHAT }` reading `mapper` as
    // the loop variable, not as a call to the outer `&mapper`.
    let mut code_param_names: Vec<String> = Vec::new();
    let mut sigilless_param_names: Vec<String> = Vec::new();
    for p in param.iter().chain(params.iter()) {
        if let Some(bare) = p.strip_prefix('&') {
            code_param_names.push(bare.to_string());
        } else if let Some(bare) = p.strip_prefix('\\') {
            sigilless_param_names.push(bare.to_string());
        }
    }
    // The single-param form stores a sigilless `\name` without the leading `\`
    // (multi-param form keeps it), so consult the ParamDef sigilless flags too.
    for pd in param_def.iter().chain(params_def.iter()) {
        collect_sigilless_param_names(pd, &mut sigilless_param_names);
    }
    let block_input = rest;
    let (rest, body) = if !code_param_names.is_empty() || !sigilless_param_names.is_empty() {
        let (r, _) = parse_char(rest, '{')?;
        super::super::simple::push_scope();
        for name in &code_param_names {
            super::super::simple::register_user_sub(name);
        }
        for name in &sigilless_param_names {
            super::super::simple::register_user_term_symbol(name);
        }
        let mut result = block_inner(r);
        super::super::simple::finish_block_anon_states(&mut result);
        super::super::simple::pop_scope();
        result?
    } else {
        block(rest)?
    };
    // `consumed_span` rather than an `input.len() - rest.len()` subtraction: a
    // heredoc inside the body whose marker line carries trailing code resumes the
    // parse on a freshly built buffer, so `rest` is not a tail slice of
    // `block_input` and the subtraction lands at an arbitrary offset — a
    // mid-character one panics (#7954). Falling back to the whole remaining source
    // can only over-detect `&?BLOCK`, which enables the block-magic binding rather
    // than dropping it.
    let consumed_block =
        crate::parser::expr::consumed_span(block_input, rest).unwrap_or(block_input);
    let uses_block_magic = consumed_block.contains("&?BLOCK");
    // When no explicit params, collect placeholder variables from the body
    let (param, params) = if param.is_none() && params.is_empty() {
        match placeholder_loop_params(&body) {
            Some(derived) => derived,
            None => (param, params),
        }
    } else {
        (param, params)
    };
    let spans = super::parsed_block::block_spans(block_start, block_input, rest, &body);
    let stmt = Stmt::For {
        iterable,
        param,
        param_def: Box::new(param_def),
        params,
        params_def,
        body,
        label: None,
        mode,
        rw_block,
        explicit_zero_params,
        is_statement_modifier: false,
        uses_block_magic,
    };
    Ok((rest, super::parsed_block::finish_for(stmt, spans)))
}

/// Collect sigilless terms throughout a destructuring loop signature.
///
/// A destructured for parameter stores its nested parameters on the synthetic
/// unpack parameter's sub_signature, rather than in params_def.
// Cost: O(p), p = parameters and nested destructuring parameters.
fn collect_sigilless_param_names(param: &ParamDef, names: &mut Vec<String>) {
    if param.sigilless && !names.contains(&param.name) {
        names.push(param.name.clone());
    }
    if let Some(nested) = &param.sub_signature {
        for param in nested {
            collect_sigilless_param_names(param, names);
        }
    }
}

/// Derive a `for` loop's implicit signature from the placeholder variables
/// (`$^a`, `$^b`, ...) declared by its body block, or `None` when the body
/// declares none. Shared by the `for LIST { ... }` statement form and by the
/// `{ ... } for LIST` statement-modifier form, which is the same loop written
/// the other way round and must derive the same signature.
pub fn placeholder_loop_params(body: &[Stmt]) -> Option<(Option<String>, Vec<String>)> {
    let placeholders = collect_placeholders_shallow(body);
    match placeholders.len() {
        0 => None,
        // A single placeholder binds as the loop param (and also sets `$_`).
        1 => Some((Some(placeholders[0].clone()), Vec::new())),
        // Multiple placeholders make the block arity N, so the loop consumes
        // N elements per iteration (`for 1..8 { $^a + $^b }` sums pairs).
        // Bind them all as multi-params with `param = None`, matching the
        // explicit `-> $^a, $^b` signature form; the single-`param` + extra
        // `params` split does not correctly bind the 2nd+ placeholder.
        _ => Some((None, placeholders)),
    }
}
