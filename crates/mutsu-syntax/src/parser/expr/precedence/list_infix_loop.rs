use super::*;

/// The diagnosis rakudo gives for a `[...]` sitting in *infix* position whose
/// content is not an infix operator at all.
///
/// A bracket group after a complete term is the reduce metaoperator, so its
/// content has to name an infix: `@arr [0]` (and `@arr [foo]`, with `foo`
/// undeclared) is `X::Syntax::Missing`, "Missing infix inside []", never the
/// generic "Confused". Only names that cannot be an infix qualify — an
/// in-scope `infix:<foo>` used as `@a [foo] @b` is a real reduce and its own
/// right-hand side failure keeps the ordinary "expected expression" wording.
///
/// Deliberately SOFT, for the same reason [`PError::infix_in_term_position`]
/// is: the caller may still back out of this hypothesis and let another
/// production parse the text. The `"X::Type: text"` convention is what
/// promotes the diagnosis over "Confused." once every alternative has failed.
fn missing_infix_inside_brackets(name: &str, input: &str) -> Option<PError> {
    if crate::parser::stmt::simple::is_user_defined_infix(name) {
        return None;
    }
    Some(PError::raw_with_what(
        "X::Syntax::Missing: Missing infix inside []".to_string(),
        Some(input.len()),
        "X::Syntax::Missing",
        "infix inside []",
    ))
}

/// Shared loop for Z/X meta operators and infix function calls.
/// Modifies `left` in place and returns the remaining input.
pub fn parse_list_infix_loop<'a>(
    input: &'a str,
    orig_input: &str,
    left: &mut Expr,
    current_assoc_key: &mut Option<String>,
) -> Result<&'a str, PError> {
    parse_list_infix_loop_impl(
        input,
        orig_input,
        left,
        current_assoc_key,
        true,
        ListInfixOperand::Range,
    )
}

/// Like `parse_list_infix_loop`, but does NOT consume feed operators
/// (`==>`/`<==`/`==>>`/`<<==`). Used to extend a listop *argument*: the
/// list-infix operators (Z/X/meta/infix-func) bind tighter than the listop's
/// comma, but a trailing feed stays outside the call (`grep {...} ==> @b`).
pub fn parse_list_infix_loop_no_feed<'a>(
    input: &'a str,
    orig_input: &str,
    left: &mut Expr,
    current_assoc_key: &mut Option<String>,
) -> Result<&'a str, PError> {
    parse_list_infix_loop_impl(
        input,
        orig_input,
        left,
        current_assoc_key,
        false,
        ListInfixOperand::Range,
    )
}

/// Like `parse_list_infix_loop`, but parses each Z/X/`...` operand at the loose
/// "item" level (`operand`) rather than at `range_expr`. Used by the top-level
/// list-infix layer so `1 == 1 Z 2 == 2` is `(1 == 1) Z (2 == 2)`.
pub fn parse_list_infix_loop_with_operand<'a>(
    input: &'a str,
    orig_input: &str,
    left: &mut Expr,
    current_assoc_key: &mut Option<String>,
    allow_feed: bool,
    operand: ListInfixOperand,
) -> Result<&'a str, PError> {
    parse_list_infix_loop_impl(
        input,
        orig_input,
        left,
        current_assoc_key,
        allow_feed,
        operand,
    )
}

/// Whether the right operand of `meta` over `op` is a comma list. `Ror` and
/// its like are looser than the comma too, but take one expression, and `S,`
/// reads its own list.
// Cost: O(k), k = length of `op`.
fn takes_comma_list(meta: &str, op: &str) -> bool {
    let loose = matches!(
        op,
        "," | "and" | "or" | "xor" | "andthen" | "orelse" | "notandthen"
    );
    matches!(meta, "Z" | "X")
        || (!loose && crate::rakuast::list_infix::is_list_infix_meta(meta, op))
}

fn parse_list_infix_loop_impl<'a>(
    input: &'a str,
    orig_input: &str,
    left: &mut Expr,
    current_assoc_key: &mut Option<String>,
    allow_feed: bool,
    operand: ListInfixOperand,
) -> Result<&'a str, PError> {
    let mut rest = input;
    loop {
        let (r, _) = ws(rest)?;
        if let Some(err) = cannot_meta_ternary_error(r) {
            return Err(err);
        }
        // `$a R[and]= 42` — a metaop letter over a bracketed infix looser than
        // assignment. Checked here, before the metaop scanner takes `R[and]`
        // as a plain infix and strands the `=`, which is what left rakudo's
        // own `roast/S03-metaops/reverse.t` case reported as the generic
        // parse-error blob instead of `X::Syntax::CannotMeta`.
        if let Some(err) = cannot_meta_loose_bracket_assign_error(r) {
            return Err(err);
        }
        // `1 S, 2 S, 3`: the comma list under the `S` metaoperator (#22962).
        if r.starts_with("S,") {
            if let Some(err) = super::sequential_comma::mixed_with_comma(orig_input) {
                return Err(err);
            }
            let first = std::mem::replace(left, Expr::Literal(crate::ast::Literal::NIL));
            let (r_after, list) = super::sequential_comma::extend(r, first, operand)?;
            *left = list;
            if r_after.len() == r.len() {
                break;
            }
            rest = r_after;
            continue;
        }
        if r.starts_with("X.") && !r.starts_with("X..") {
            let after = &r[2..];
            let after_trimmed = after.trim_start();
            if after_trimmed.starts_with('"') || after_trimmed.starts_with('\'') {
                return Err(PError::expected_at(
                    "X::Obsolete: Perl . is dead. Please use ~ to concatenate strings.",
                    r,
                ));
            }
            return Err(cannot_meta_error("cross with", ".", "dotty-infix", r.len()));
        }
        if r.starts_with("Z.") && !r.starts_with("Z..") {
            let after = &r[2..];
            let after_trimmed = after.trim_start();
            if after_trimmed.starts_with('"') || after_trimmed.starts_with('\'') {
                return Err(PError::expected_at(
                    "X::Obsolete: Perl . is dead. Please use ~ to concatenate strings.",
                    r,
                ));
            }
            return Err(cannot_meta_error("zip with", ".", "dotty-infix", r.len()));
        }
        // Infixed function call: [&func], R[&func], X[&func], Z[&func]
        if let Some((modifier, name, len)) = parse_infix_func_op(r) {
            let op_key = if let Some(modifier) = modifier.as_deref() {
                format!("{modifier}[{name}]")
            } else {
                format!("[{name}]")
            };
            if let Some(prev) = current_assoc_key.as_deref()
                && prev != op_key
            {
                return Err(non_list_associative_error(prev, &op_key));
            }
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, mut right_exprs) = if modifier.as_deref() == Some("X") {
                operand.parse_comma_list(r)?
            } else {
                let (r, expr) = operand.parse_single(r).map_err(|err| {
                    enrich_expected_error(
                        err,
                        "expected expression after infixed function",
                        r.len(),
                    )
                })?;
                (r, vec![expr])
            };
            // Collect trailing colonpair adverbs (e.g., `3 zin 4 :x(5)`)
            let mut r = r;
            loop {
                let (r2, _) = ws(r)?;
                if r2.starts_with(':')
                    && !r2.starts_with("::")
                    && let Ok((r3, adverb)) = crate::parser::primary::colonpair_expr(r2)
                {
                    right_exprs.push(adverb);
                    r = r3;
                } else {
                    break;
                }
            }
            // `[&name]` calls the callable the `&name` TERM denotes -- the
            // lexical `&name` (a `my &op`, a `&op` parameter), falling back to
            // a routine of that name -- exactly like the `[&TERM]` spelling
            // below; the `R`/`X`/`Z` meta prefixes reverse / cross / zip with
            // it. Lowering it to `Expr::InfixFunc` instead resolved `name` as
            // an `infix:<name>` operator at run time: `[&cmp]` over a lexical
            // `&cmp` ran the builtin `cmp`, a `&op` parameter was not found at
            // all, and `X`/`Z` never crossed or zipped (#9464).
            let op = InfixTermOp {
                modifier: modifier.as_deref().and_then(|m| m.chars().next()),
                callable: Expr::CodeVar(name),
                len,
            };
            *left = infix_term_call(op, left.clone(), right_exprs);
            *current_assoc_key = Some(op_key);
            rest = r;
            continue;
        }
        // `[&TERM]` for any other `&`-term (`[&($f)]`, `[&infix:<+>]`), with
        // the same meta prefixes: lowered to a call on the callable.
        if let Some(op) = parse_infix_term_op(r) {
            let op_key = r[..op.len].to_string();
            if let Some(prev) = current_assoc_key.as_deref()
                && prev != op_key
            {
                return Err(non_list_associative_error(prev, &op_key));
            }
            let r = &r[op.len..];
            let (r, _) = ws(r)?;
            let (r, right_exprs) = if op.modifier == Some('X') {
                operand.parse_comma_list(r)?
            } else {
                let (r, expr) = operand.parse_single(r).map_err(|err| {
                    enrich_expected_error(
                        err,
                        "expected expression after infixed function",
                        r.len(),
                    )
                })?;
                (r, vec![expr])
            };
            *left = infix_term_call(op, left.clone(), right_exprs);
            *current_assoc_key = Some(op_key);
            rest = r;
            continue;
        }
        // Negated bracket infix operators: ![op]
        if let Some(r_after_bang) = r.strip_prefix('!')
            && let Some(bracket_infix) = parse_bracket_infix_op(r_after_bang)
        {
            match bracket_infix {
                BracketInfix::PlainOp(op, len) => {
                    let r = &r[1 + len..];
                    let (r, _) = ws(r)?;
                    let (r, right) = range_expr(r).map_err(|err| {
                        enrich_expected_error(
                            err,
                            "expected expression after negated bracket infix op",
                            r.len(),
                        )
                    })?;
                    let binary = if let Some(tk) = op_str_to_token_kind(&op) {
                        Expr::Binary {
                            left: Box::new(left.clone()),
                            op: tk,
                            right: Box::new(right),
                            form: Default::default(),
                        }
                    } else {
                        Expr::InfixFunc {
                            name: op,
                            left: Box::new(left.clone()),
                            right: vec![right],
                            modifier: None,
                        }
                    };
                    let is_binary = matches!(binary, Expr::Binary { .. });
                    let negation = Expr::Unary {
                        op: TokenKind::Bang,
                        expr: Box::new(binary),
                        word: false,
                    };
                    // RakuAST keeps `MetaInfix::Negate` at the application
                    // (its brackets are recovered from the source, #18504).
                    *left = if is_binary {
                        Expr::spelled(negation, || crate::ast::spelled::Spelling::NegatedInfix)
                    } else {
                        negation
                    };
                    rest = r;
                    continue;
                }
                BracketInfix::MetaOp(meta, op, len) => {
                    let r = &r[1 + len..];
                    let (r, _) = ws(r)?;
                    let (r, right) = range_expr(r).map_err(|err| {
                        enrich_expected_error(
                            err,
                            "expected expression after negated bracket meta infix op",
                            r.len(),
                        )
                    })?;
                    *left = Expr::Unary {
                        op: TokenKind::Bang,
                        expr: Box::new(Expr::MetaOp {
                            meta,
                            op,
                            left: Box::new(left.clone()),
                            right: Box::new(right),
                        }),
                        word: false,
                    };
                    rest = r;
                    continue;
                }
                BracketInfix::UserInfix(name, len) => {
                    let r = &r[1 + len..];
                    let (r, _) = ws(r)?;
                    let (r, right) = range_expr(r).map_err(|err| {
                        enrich_expected_error(
                            err,
                            "expected expression after negated bracket user infix op",
                            r.len(),
                        )
                    })?;
                    *left = Expr::Unary {
                        op: TokenKind::Bang,
                        expr: Box::new(Expr::InfixFunc {
                            name,
                            left: Box::new(left.clone()),
                            right: vec![right],
                            modifier: None,
                        }),
                        word: false,
                    };
                    rest = r;
                    continue;
                }
            }
        }
        // Bracketed hyper infix: `1 [»+«] 2`.
        if crate::parser::stmt::assign::parse_bracket_meta_assign_op(r).is_none()
            && let Some((op, dwim_left, dwim_right, len)) = parse_bracket_hyper_op(r)
        {
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = range_expr(r).map_err(|err| {
                enrich_expected_error(err, "expected expression after bracket hyper op", r.len())
            })?;
            *left = Expr::HyperOp {
                op,
                left: Box::new(left.clone()),
                right: Box::new(right),
                dwim_left,
                dwim_right,
            };
            rest = r;
            continue;
        }
        // Bracket infix operators: [+], [R-], [Z*], [Z[cmp]], [blue], etc.
        // But `[op]=` (immediately followed by `=`, not `==`) is a bracket
        // meta-op *compound assignment* (`%h<k> [R//]= $v`), not an infix op —
        // bail so the enclosing assignment handler consumes it. Without this the
        // loop would grab `[R//]` as an infix and choke on the trailing `=`.
        if crate::parser::stmt::assign::parse_bracket_meta_assign_op(r).is_none()
            && let Some(bracket_infix) = parse_bracket_infix_op(r)
        {
            match bracket_infix {
                BracketInfix::PlainOp(op, len) => {
                    let r = &r[len..];
                    let (r, _) = ws(r)?;
                    let (r, right) = range_expr(r).map_err(|err| {
                        enrich_expected_error(
                            err,
                            "expected expression after bracket infix op",
                            r.len(),
                        )
                    })?;
                    // Resolve plain op to a Binary expr
                    if let Some(tk) = op_str_to_token_kind(&op) {
                        *left = Expr::Binary {
                            left: Box::new(left.clone()),
                            op: tk,
                            right: Box::new(right),
                            form: Default::default(),
                        };
                    } else {
                        // Unknown plain op: treat as user-defined infix
                        *left = Expr::InfixFunc {
                            name: op,
                            left: Box::new(left.clone()),
                            right: vec![right],
                            modifier: None,
                        };
                    }
                    rest = r;
                    continue;
                }
                BracketInfix::MetaOp(meta, op, len) => {
                    let r = &r[len..];
                    let (r, _) = ws(r)?;
                    let needs_comma_list = takes_comma_list(&meta, &op);
                    let (r, right) = if needs_comma_list {
                        let (r, items) = operand.parse_comma_list(r)?;
                        if items.len() == 1 {
                            (r, items.into_iter().next().unwrap())
                        } else {
                            (r, Expr::ArrayLiteral(items))
                        }
                    } else {
                        range_expr(r).map_err(|err| {
                            enrich_expected_error(
                                err,
                                "expected expression after bracket meta infix op",
                                r.len(),
                            )
                        })?
                    };
                    let (r, right) = if meta == "X" {
                        let (r_ws, _) = ws(r)?;
                        if let Some(after_op) = r_ws.strip_prefix("~~") {
                            let (after_op, _) = ws(after_op)?;
                            let (r_after_rhs, rhs_expr) =
                                junctive_expr_mode(after_op, ExprMode::Full).map_err(|err| {
                                    enrich_expected_error(
                                        err,
                                        "expected expression after smartmatch",
                                        after_op.len(),
                                    )
                                })?;
                            (
                                r_after_rhs,
                                Expr::Binary {
                                    left: Box::new(right),
                                    op: TokenKind::SmartMatch,
                                    right: Box::new(rhs_expr),
                                    form: Default::default(),
                                },
                            )
                        } else {
                            (r_ws, right)
                        }
                    } else {
                        (r, right)
                    };
                    if op == "=" && (meta == "X" || meta == "Z") {
                        let kind = crate::ast::parsed::BracketedMeta::from_spelling(&meta)
                            .expect("X and Z are bracketed metaoperators");
                        *left = crate::parser::stmt::assign::written_meta_assignment(
                            left.clone(),
                            kind,
                            1,
                            op,
                            right,
                        )?;
                        rest = r;
                        continue;
                    }
                    *left = Expr::MetaOp {
                        meta,
                        op,
                        left: Box::new(left.clone()),
                        right: Box::new(right),
                    };
                    rest = r;
                    continue;
                }
                BracketInfix::UserInfix(name, len) => {
                    let bracket = r;
                    let r = &r[len..];
                    let (r, _) = ws(r)?;
                    let (r, right) = range_expr(r).map_err(|err| {
                        if let Some(diag) = missing_infix_inside_brackets(&name, bracket) {
                            return diag;
                        }
                        enrich_expected_error(
                            err,
                            "expected expression after bracket user infix op",
                            r.len(),
                        )
                    })?;
                    *left = Expr::InfixFunc {
                        name,
                        left: Box::new(left.clone()),
                        right: vec![right],
                        modifier: None,
                    };
                    rest = r;
                    continue;
                }
            }
        }
        // `$a RR~= 2` is an assignment, which the enclosing parser reads.
        if r.starts_with("RR") && parse_compound_assign_op(r).is_some() {
            break;
        }
        // Meta operators: R-, X+, Z~, bare Z, bare X, R[...], etc.
        if let Some((stripped, meta, op_name)) = parse_meta_compound_assign_op(r)
            && meta == "R"
        {
            let (r, _) = ws(stripped)?;
            let (r, rhs) = parse_assign_expr_or_comma(r).map_err(|err| {
                enrich_expected_error(
                    err,
                    "expected expression after reverse meta compound assignment",
                    r.len(),
                )
            })?;
            *left = crate::parser::stmt::assign::written_reverse_assignment(
                left.clone(),
                &op_name,
                rhs,
            );
            rest = r;
            continue;
        }
        // `(my @c) Z+= 1, 2`, `$a X~= <a b>`: the metaoperator over an
        // assignment infix mutates the left cells in place, as the statement
        // form does (#22962).
        if let Some((stripped, meta, op_name)) = parse_meta_compound_assign_op(r)
            && (meta == "X" || meta == "Z")
            && op_name != "="
        {
            let (r, _) = ws(stripped)?;
            let (r, rhs) = parse_assign_expr_or_comma(r).map_err(|err| {
                enrich_expected_error(err, "expected expression after meta assignment", r.len())
            })?;
            *left = Expr::MetaOp {
                op: format!("{op_name}="),
                meta,
                left: Box::new(left.clone()),
                right: Box::new(rhs),
            };
            rest = r;
            continue;
        }
        // `X=` and `Z=` are assignment infixes, so their RHS is the entire
        // comma list even when this parser is inside another expression (for
        // example, the initializer in `my @b = @a Z= 1, 2`). Preserve the
        // assignment node here; the statement-level path cannot see this
        // operator when it is nested in an initializer or call argument.
        if let Some((stripped, meta, op_name)) = parse_meta_compound_assign_op(r)
            && (meta == "X" || meta == "Z")
            && op_name == "="
        {
            let (r, _) = ws(stripped)?;
            let (r, rhs) = parse_assign_expr_or_comma(r).map_err(|err| {
                enrich_expected_error(err, "expected expression after meta assignment", r.len())
            })?;
            let kind = crate::ast::parsed::BracketedMeta::from_spelling(&meta)
                .expect("X and Z are bracketed metaoperators");
            *left = crate::parser::stmt::assign::written_meta_assignment(
                left.clone(),
                kind,
                0,
                op_name,
                rhs,
            )?;
            *current_assoc_key = Some(format!("{meta}="));
            rest = r;
            continue;
        }
        // The same rewrite for `X`/`Z` over an assignment infix, for the
        // lvalue shapes the variable-name assign paths never see: a literal
        // list (`($a, $b) X+= 2, 3`). `X+=` is `X` applied to the infix `+=`,
        // whose AST is `MetaOp { op: "+=" }` — exactly what the bracketed
        // `($a, $b) X[+=] 2, 3` already produced here via `parse_meta_op`, and
        // what the compiler's `ArrayLiteral` branch distributes back across
        // the individual containers. Without this the scan below took `X+` and
        // choked on the stranded `=`, so the unbracketed spelling did not
        // parse at all (#9046).
        //
        // Restricted to a literal-list left on purpose. A `$`/`@` variable
        // left is rewritten by `assign_stmt` / `try_assign` (#9033), whose
        // comma-boundary logic needs `expression()` to leave the operator
        // alone — the same reason the bracket branch in `precedence/logic.rs`
        // limits itself to subscripted lvalues.
        if (matches!(left, Expr::ArrayLiteral(_))
            || matches!(&left, Expr::Grouped(inner) if matches!(inner.as_ref(), Expr::ArrayLiteral(_))))
            && let Some((stripped, meta, op_name)) = parse_meta_compound_assign_op(r)
            && (meta == "X" || meta == "Z")
            && op_name != "="
        {
            let (r, _) = ws(stripped)?;
            let (r, rhs) = parse_assign_expr_or_comma(r).map_err(|err| {
                enrich_expected_error(
                    err,
                    "expected expression after meta compound assignment",
                    r.len(),
                )
            })?;
            *left = Expr::MetaOp {
                meta,
                op: format!("{op_name}="),
                left: Box::new(left.clone()),
                right: Box::new(rhs),
            };
            rest = r;
            continue;
        }
        if let Some((meta, op, len)) = parse_meta_op(r) {
            // A reversed range meta-op (`R..`, `R^..`, `R..^`, `R^..^`) carries the
            // same precedence worry as a plain range: `|4 R.. 5` / `~4 R.. 5` mean
            // `|(4 R.. 5)` / `~(4 R.. 5)`, not `(|4) R.. 5`. Fire the worry off the
            // ORIGINAL input text (parentheses are transparent in the AST), matching
            // the direct-range path in `range_expr`.
            if matches!(op.as_str(), ".." | "..^" | "^.." | "^..^") {
                check_range_precedence_worry(orig_input)?;
            }
            let op_key = format!("{meta}{op}");
            if let Some(prev) = current_assoc_key.as_deref()
                && prev != op_key
            {
                return Err(non_list_associative_error(prev, &op_key));
            }
            if meta == "X"
                && op == "cmp"
                && matches!(
                    &left,
                    Expr::MetaOp {
                        meta: prev_meta,
                        op: prev_op,
                        ..
                    } if prev_meta == "X" && prev_op == "cmp"
                )
            {
                return Err(non_associative_error("Xcmp"));
            }
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let needs_comma_list = takes_comma_list(&meta, &op);
            let (r, right) = if needs_comma_list {
                let (r, items) = operand.parse_comma_list(r)?;
                if items.len() == 1 {
                    // `1 S, 2 Z 3 S, 4`: `Z` is looser than either comma.
                    super::sequential_comma::extend(r, items.into_iter().next().unwrap(), operand)?
                } else {
                    (r, Expr::ArrayLiteral(items))
                }
            } else {
                // `R=>` is as loose as item assignment (#23347).
                let read = if meta == "R" && super::list_infix_top::is_pair_infix(&op) {
                    item_expr(r, ExprMode::NoSequenceNoFeed)
                } else {
                    range_expr(r)
                };
                read.map_err(|err| {
                    enrich_expected_error(err, "expected expression after meta operator", r.len())
                })?
            };
            let (r, right) = if meta == "X" {
                let (r_ws, _) = ws(r)?;
                if let Some(after_op) = r_ws.strip_prefix("~~") {
                    let (after_op, _) = ws(after_op)?;
                    let (r_after_rhs, rhs_expr) = junctive_expr_mode(after_op, ExprMode::Full)
                        .map_err(|err| {
                            enrich_expected_error(
                                err,
                                "expected expression after smartmatch",
                                after_op.len(),
                            )
                        })?;
                    (
                        r_after_rhs,
                        Expr::Binary {
                            left: Box::new(right),
                            op: TokenKind::SmartMatch,
                            right: Box::new(rhs_expr),
                            form: Default::default(),
                        },
                    )
                } else {
                    (r_ws, right)
                }
            } else {
                (r, right)
            };
            *left = match crate::parser::primary::misc::user_short_circuit_infix(&op) {
                Some(name) if meta == "X" || meta == "Z" => infix_term_call(
                    InfixTermOp {
                        modifier: meta.chars().next(),
                        callable: Expr::CodeVar(name),
                        len,
                    },
                    left.clone(),
                    vec![right],
                ),
                _ => Expr::MetaOp {
                    meta,
                    op,
                    left: Box::new(left.clone()),
                    right: Box::new(right),
                },
            };
            *current_assoc_key = Some(op_key);
            rest = r;
            continue;
        }
        let ws_before = &rest[..rest.len() - r.len()];
        // A feed operator may start a continuation line -- `==>` and `<==` are symbol
        // operators that can never begin a statement, so crossing a newline is
        // unambiguous. (The user-defined infix *word* below keeps the newline guard: a
        // bare identifier opening the next line would otherwise be eaten as an infix.)
        if allow_feed && let Some((feed_op, len)) = parse_feed_op(r) {
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = (if matches!(feed_op, FeedOp::ToLeft | FeedOp::AppendLeft) {
                sequence_expr(r)
            } else {
                range_expr(r)
            })
            .map_err(|err| {
                enrich_expected_error(err, "expected expression after feed operator", r.len())
            })?;
            // A feed is looser than the comma: `@p <== grep { $_ } <== 3, 4`
            // feeds the list `3, 4`, as a declaration feed does.
            let (r, right) = if matches!(feed_op, FeedOp::ToLeft | FeedOp::AppendLeft) {
                super::feed::leftward_source_list(r, right)?
            } else {
                (r, right)
            };
            *left = make_feed_node(feed_op, left.clone(), right);
            rest = r;
            continue;
        }
        // User-defined infix words (e.g. via my &infix:<...> = ...,
        // `42 same-in-Int "42"`) and CORE infix words with no dedicated parser.
        //
        // Only operators explicitly pushed down to (or below) the list-infix
        // level with `is looser` (or to the comma level with `is equiv<,>`)
        // are handled here. A trait-less custom infix
        // defaults to ADDITIVE precedence in rakudo, so it is handled by
        // `additive_expr` instead — which is why `1 op 2 ?? "y" !! "n"` is
        // `(1 op 2) ?? ...` and not a parse error.
        //
        // Do not span statement boundaries across newlines — unless the word is
        // an operator the parser has seen declared, which is unambiguous (see
        // `is_declared_custom_infix_word`).
        let is_minmax = parse_custom_infix_word(r).is_some_and(|(name, _)| name == "minmax");
        if is_minmax
            && let Some(prev) = current_assoc_key.as_deref()
            && prev != "minmax"
        {
            return Err(non_list_associative_error(prev, "minmax"));
        }
        if (!ws_before.contains('\n') || super::custom_infix::is_declared_custom_infix_word(r))
            && let Some(new_rest) = super::custom_infix::try_custom_infix_word(
                r,
                left,
                i32::MIN,
                // Up to the comma level: an operator declared `is equiv<,>`
                // has no tighter layer to land in.
                crate::parser::stmt::simple::PREC_COMMA,
                &|s| operand.parse_single(s),
            )?
        {
            if is_minmax {
                *current_assoc_key = Some("minmax".to_string());
            }
            rest = new_rest;
            continue;
        }
        break;
    }
    Ok(rest)
}
