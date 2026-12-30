use super::*;
use crate::parser::fat_arrow::FatArrow;

/// Does `rest` -- the input immediately after a parenthesized-assignment's
/// closing `)` -- start with something an ENCLOSING layer is responsible for
/// consuming (a comma list, a trailing word-logical/statement-modifier
/// re-attached above this precedence level, an enclosing bracket, etc.), as
/// opposed to a tighter infix/postfix operator that must still bind to the
/// group itself?
///
/// Used by [`try_parse_assign_expr`]'s callers to decide whether a
/// successful parenthesized-assignment shortcut (`($b = 2)` recognized as a
/// complete `Expr::AssignExpr`, stopping right after the `)`) is really the
/// whole answer. When it is NOT -- e.g. `($b = 2) / 2`, where `/` still needs
/// to apply to the whole group -- the caller must discard the shortcut and
/// re-parse via the general expression grammar instead, which recognizes the
/// same inner assignment through `paren_expr` (wrapping it in
/// `Expr::Grouped`) and then correctly continues through the normal
/// infix/postfix precedence chain (see `fixes #6953`).
pub(in crate::parser) fn paren_assign_rhs_is_complete(rest: &str) -> bool {
    let Ok((rest, _)) = ws(rest) else {
        return true;
    };
    if rest.is_empty() {
        return true;
    }
    if rest.starts_with(';')
        || rest.starts_with(')')
        || rest.starts_with('}')
        || rest.starts_with(']')
    {
        return true;
    }
    if rest.starts_with(",,") {
        return false;
    }
    if rest.starts_with(',') || rest.starts_with_fat_arrow() {
        return true;
    }
    // Loose word-logicals and statement modifiers are looser than assignment
    // and are re-attached by an enclosing layer (`word_logical_split`,
    // `parse_statement_modifier`) -- they must not be treated as "more RHS".
    const WORD_TERMINATORS: [&str; 11] = [
        "andthen",
        "notandthen",
        "orelse",
        "and",
        "or",
        "xor",
        "if",
        "unless",
        "while",
        "until",
        "for",
    ];
    for kw in WORD_TERMINATORS {
        if let Some(after) = rest.strip_prefix(kw) {
            let is_boundary = after
                .chars()
                .next()
                .map(|c| !c.is_alphanumeric() && c != '_')
                .unwrap_or(true);
            if is_boundary {
                return true;
            }
        }
    }
    false
}

/// Parse a single argument in colon method-call syntax (.method: arg1, arg2).
/// Tries colonpair first (:name, :$var, :!flag, :0port), then expression.
pub fn parse_colon_method_arg(input: &str) -> PResult<'_, Expr> {
    if input.starts_with(':')
        && !input.starts_with("::")
        && let Ok(result) = crate::parser::primary::misc::colonpair_expr(input)
    {
        return Ok(result);
    }
    expression(input)
}

/// Parse the whole colon-argument list of a `.=method: a, b` call. `input` must
/// start at the `:`.
///
/// The one place this list is parsed. It used to be four byte-identical inline
/// loops (declaration, assignment statement, `has` default, `constant`), which is
/// how the list-infix lift below came to be missing from all of them while the
/// ordinary postfix `.method: …` path had it.
pub fn parse_colon_args(input: &str) -> PResult<'_, Vec<Expr>> {
    parse_colon_args_with(input, parse_colon_method_arg)
}

/// [`parse_colon_args`] with the per-argument parser supplied by the caller:
/// a topic call (`.method: a, b`) stops each argument at the loose
/// word-logical operators, so `.contains: 'a' and .contains: 'b'` is two calls.
/// Everything else -- the sequence-argument lift, adjacent colonpairs, and the
/// trailing comma before a terminator or statement modifier -- is shared.
pub fn parse_colon_args_with(
    input: &str,
    parse_arg: fn(&str) -> PResult<'_, Expr>,
) -> PResult<'_, Vec<Expr>> {
    let r = &input[1..];
    let (r, _) = ws(r)?;
    // `.abs: for $a`: an empty list.
    if r.is_empty()
        || r.starts_with([';', '}', ')', ']'])
        || crate::parser::stmt::modifier::is_stmt_modifier_after_trailing_comma(r)
    {
        return Ok((r, Vec::new()));
    }
    // Raku's list-infix operators are LOOSER than the comma separating the
    // arguments, so `.= new: 10, 20 ... 100` is ONE sequence argument whose seed
    // is the whole comma level — exactly as `(10, 20 ... 100)` in parens. Parsed
    // per-argument, the seed was only the *last* element, so
    // `my CArray[uint16] $a .= new: 10, 20 ... 100` (NativeHelpers::Blob's
    // `03-pointer.t`) built 10, 20, 21, 22, … instead of 10, 20, 30, ….
    if let Some(result) = crate::parser::primary::try_parse_sequence_arg_list(r) {
        let (r_seq, seq) = result?;
        return Ok((r_seq, vec![seq]));
    }
    let (r, first_arg) = parse_arg(r)?;
    let mut args = vec![first_arg];
    let mut r_inner = r;
    loop {
        let (r2, _) = ws(r_inner)?;
        // Adjacent colonpairs without comma.
        if r2.starts_with(':')
            && !r2.starts_with("::")
            && let Ok((r3, arg)) = crate::parser::primary::misc::colonpair_expr(r2)
        {
            args.push(arg);
            r_inner = r3;
            continue;
        }
        if !r2.starts_with(',') {
            break;
        }
        let r2 = &r2[1..];
        let (r2, _) = ws(r2)?;
        // Trailing comma before `;`, `}`, the close of an enclosing group
        // (`)` / `]`), or a statement modifier — the comma is
        // an empty list slot, exactly as in the listop argument path (see
        // `is_stmt_modifier_after_trailing_comma`). Without the modifier case,
        // `self.set-from-file: $!browser, #`[ $.debug ] unless $driver;`
        // (WebDriver2) demanded one more argument and read `unless …` as it.
        if r2.starts_with([';', '}', ')', ']'])
            || r2.is_empty()
            || crate::parser::stmt::modifier::is_stmt_modifier_after_trailing_comma(r2)
        {
            r_inner = r2;
            break;
        }
        let (r2, next) = parse_arg(r2)?;
        args.push(next);
        r_inner = r2;
    }
    // The same looser-than-comma rule for the `Z`/`X` meta-ops and `minmax`.
    Ok((
        r_inner,
        crate::parser::primary::lift_list_infix_in_arg_list(args),
    ))
}

/// Try to parse a single assignment expression: $var op= expr or $var = expr.
/// Returns the expression as Expr::AssignExpr.
///
/// The loose word-logicals are looser than any item or list assignment, so
/// `$x = 0 or 5` is `($x = 0) or 5`: the assignment is their left operand.
// Cost: O(n), n = length of the expression.
pub(in crate::parser) fn try_parse_assign_expr(input: &str) -> PResult<'_, Expr> {
    let (rest, assigned) = assign_expr_before_word_logical(input)?;
    if input.starts_with('(') {
        return Ok((rest, assigned));
    }
    crate::parser::stmt::word_logical_split::wrap_trailing_word_logical_expr(rest, assigned)
}

/// [`try_parse_assign_expr`] that leaves a following loose word-logical in the
/// stream, as the right side of another assignment and one listop argument need.
// Cost: O(n), n = length of the expression.
pub(in crate::parser) fn assign_expr_before_word_logical(input: &str) -> PResult<'_, Expr> {
    if input.starts_with('(') {
        if !looks_like_parenthesized_assignment(input) {
            return Err(PError::expected("assignment expression"));
        }
        return parenthesized_assign_expr(input);
    }
    let sigil = input.as_bytes().first().copied().unwrap_or(0);
    if sigil == b'$' && input.as_bytes().get(1).is_some_and(|c| *c == b'=') {
        return Err(PError::expected("assignment expression"));
    }
    // `f(&c = sub { ... })`, `my $x = &Pkg::name = &f`: a code variable is an
    // item container too (#20580).
    if sigil == b'&' && !input.starts_with("&&") {
        let (r, target) = crate::parser::primary::var::code_var(input)?;
        if !matches!(target, Expr::CodeVar(_)) {
            return Err(PError::expected("assignment expression"));
        }
        let (r, _) = ws(r)?;
        let Some(after_eq) = r
            .strip_prefix('=')
            .filter(|after| !after.starts_with(['=', '>', '~', ':']))
        else {
            return Err(PError::expected("assignment expression"));
        };
        let (rest, _) = ws(after_eq)?;
        let (rest, rhs) = match assign_expr_before_word_logical(rest) {
            Ok(parsed) => parsed,
            Err(_) => expression_no_word_logical(rest)?,
        };
        return Ok((rest, super::written_assignment(target, rhs)));
    }
    if sigil != b'$' && sigil != b'@' && sigil != b'%' {
        return Err(PError::expected("assignment expression"));
    }
    // `$bar` declared as a term (`constant term:<$bar> = ...`) is not a
    // variable; the expression grammar reads it as the term (#9566).
    if matches!(
        crate::parser::stmt::simple::match_user_declared_term_symbol(input),
        Some((_, _, false))
    ) {
        return Err(PError::expected("assignment expression"));
    }
    let (r, var) = crate::parser::stmt::lexical_var_name(input)?;
    // A bare-`$` assignment target is an anonymous state variable; mint it a
    // unique per-occurrence name, exactly as `assign_stmt` does — see the note
    // there, including the guard: a following `.`/subscript means the
    // collapsed `__ANON_STATE#` is load-bearing (`$.attr op= …` resolves it
    // to `self`), so only a directly-assigned bare `$` is minted. (This path
    // serves the parenthesized/expression form, e.g. the classify callback
    // `{ ~($ ~= $_) }`.)
    let var = if sigil == b'$'
        && var == "__ANON_STATE#"
        && crate::parser::primary::var::bare_dollar_is_assign_target(r)
    {
        crate::parser::primary::var::mint_anon_state_name()
    } else {
        var
    };

    // Handle subscripted lvalues: @a[1] = ..., %h{key} = ..., %h<key> = ...
    if r.starts_with('[') || r.starts_with('{') || r.starts_with('<') {
        // `[...]` is a positional subscript; `{...}`/`<...>` are associative.
        // The resulting IndexAssign MUST carry the right flag so the VM routes a
        // user Associative/Positional object to BIND-KEY/ASSIGN-KEY vs
        // BIND-POS/ASSIGN-POS (a wrong `is_positional` sent a `%h<k> := v` to the
        // non-existent BIND-POS, dropping to the generic path that replaced the
        // whole tied container).
        let (r_after, index_expr, is_positional, spelling) =
            if let Some(inner) = r.strip_prefix('<') {
                // `<...>` is word-quoting (a literal string key), NOT an expression.
                // Parsing the inside as an expression mis-reads `%h<b> := 5` — `b>`
                // is taken as a `b > ...` comparison, so the chained bind never
                // parses. Split the content into angle words instead, exactly as the
                // postfix `<key>` subscript parser does. `<=`, `<<`, `<=>`, and any
                // non-word content fall through to Err (a real comparison / not an
                // lvalue), letting the caller re-parse as an expression.
                let Some(end) = inner.find('>') else {
                    return Err(PError::expected("assignment expression"));
                };
                let keys = crate::parser::helpers::split_angle_words(&inner[..end]);
                if keys.is_empty()
                    || !keys.iter().all(|k| {
                        !k.is_empty()
                            && k.chars()
                                .all(crate::parser::expr::is_conservative_angle_key_char)
                    })
                {
                    return Err(PError::expected("assignment expression"));
                }
                let index_expr = if keys.len() == 1 {
                    Expr::Literal(crate::ast::Literal::str(keys[0].to_string()))
                } else {
                    Expr::ArrayLiteral(
                        keys.into_iter()
                            .map(|k| Expr::Literal(crate::ast::Literal::str(k.to_string())))
                            .collect(),
                    )
                };
                let (r_after, _) = ws(&inner[end + 1..])?;
                (r_after, index_expr, false, crate::ast::IndexSpelling::Angle)
            } else {
                let closing = if r.as_bytes()[0] == b'[' { ']' } else { '}' };
                let is_positional = closing == ']';
                let (r_idx, _) = parse_char(r, r.as_bytes()[0] as char)?;
                // A subscript body opening with `||` is the DIMENSION SPLAT
                // (`%h{||@dims}`, `@a[||@dims]`): the list supplies the semicolon
                // dimensions, and the postfix parser lowers it to a `MultiDimIndex`.
                // It is not an index expression that happens to begin with a stacked
                // Slip contextualizer, so decline it here and let that path have the
                // subscript -- parsing it as an expression silently degrades the
                // splat to a one-dimensional slice. (Until `||` became a term at all
                // this branch failed on its own and the routing was accidental.)
                if r_idx.starts_with("||") && !r_idx.starts_with("|||") {
                    return Err(PError::expected("assignment expression"));
                }
                let (r_idx, _) = ws(r_idx)?;
                // Parse comma-separated index expressions inside brackets
                let (r_idx, first_expr) = expression(r_idx)?;
                let (mut r_idx, _) = ws(r_idx)?;
                let index_expr = if r_idx.starts_with(',') {
                    let mut items = vec![first_expr];
                    while r_idx.starts_with(',') {
                        let (r2, _) = parse_char(r_idx, ',')?;
                        let (r2, _) = ws(r2)?;
                        if r2.starts_with(closing) {
                            r_idx = r2;
                            break;
                        }
                        let (r2, next) = expression(r2)?;
                        items.push(next);
                        let (r2, _) = ws(r2)?;
                        r_idx = r2;
                    }
                    // `@a[2, 1 ... 0]`: the comma binds tighter than `...`.
                    let is_list = items.len() > 1;
                    let mut items = super::comma::normalize_comma_list_items(items);
                    match items.pop() {
                        Some(only) if is_list && items.is_empty() => only,
                        last => {
                            items.extend(last);
                            Expr::ArrayLiteral(items)
                        }
                    }
                } else {
                    first_expr
                };
                let (r_idx, _) = parse_char(r_idx, closing)?;
                let (r_after, _) = ws(r_idx)?;
                (
                    r_after,
                    index_expr,
                    is_positional,
                    crate::ast::IndexSpelling::default(),
                )
            };
        // Check for binding assignment (:= or ::=)
        if let Some(stripped) = r_after
            .strip_prefix("::=")
            .or_else(|| r_after.strip_prefix(":="))
        {
            let (rest, _) = ws(stripped)?;
            let (rest, rhs) = match assign_expr_before_word_logical(rest) {
                Ok(r) => r,
                Err(_) => expression_no_word_logical(rest)?,
            };
            // A bind takes the whole comma list (`(@a[0, 1] := 1, 2)`).
            let (rest, rhs) = super::with_comma_list(rest, rhs)?;
            let target = match sigil {
                b'@' => Expr::ArrayVar(var),
                b'%' => Expr::HashVar(var),
                _ => Expr::Var(var),
            };
            // Wrap the RHS in `Expr::IndexBindValue` so the
            // IndexAssign VM path takes *bind* semantics (write-time values, no
            // boundary truncation) rather than plain assignment — matching the
            // statement-level `:=` handler (`simple_expr_stmt::core`). Without
            // this, an expression-context indexed bind such as
            // `(@a[lazy 1,2,(4,5),4,5] := "a"...*)` (roast S09-subscript/slice.t
            // #54-55) was silently treated as `=`.
            // Indexed bind RHSs are values too: preserve a compound `*`
            // expression as WhateverCode instead of evaluating it as
            // Numeric(Whatever).
            return Ok((
                rest,
                crate::parser::index_bind_expr(
                    Box::new(target),
                    Box::new(index_expr),
                    is_positional,
                    spelling,
                    rhs,
                ),
            ));
        }
        // Check for simple assignment
        if (r_after.starts_with('=') && !r_after.starts_with("==") && !r_after.starts_with("=>"))
            || r_after.starts_with("⚛=")
        {
            let r3 = super::strip_atomic_store_assign(r_after).unwrap_or_else(|| &r_after[1..]);
            let (rest, _) = ws(r3)?;
            // The loose word-logicals bind looser than item assignment, so in an
            // expression / parenthesized context `(@a[0] = 8 andthen 0)` is
            // `(@a[0] = 8) andthen 0`. Parse the RHS no-word-logical (a chained
            // inner assignment via `try_parse_assign_expr` still handles
            // `@a[0] = @b[0] := 5`); the caller re-attaches the trailing
            // `... and ...` seeded by the IndexAssign expression itself.
            let (rest, rhs) = match assign_expr_before_word_logical(rest) {
                Ok(r) => r,
                Err(_) => expression_no_word_logical(rest)?,
            };
            let target = match sigil {
                b'@' => Expr::ArrayVar(var),
                b'%' => Expr::HashVar(var),
                _ => Expr::Var(var),
            };
            // `@a[0] ⚛= v` is the element's atomic store, not a plain assignment.
            let atomic_store = super::strip_atomic_store_assign(r_after)
                .filter(|_| !matches!(index_expr, Expr::ArrayLiteral(_)))
                .and_then(|_| {
                    super::atomic_elem_store_call(
                        &Expr::Index {
                            target: Box::new(target.clone()),
                            index: Box::new(index_expr.clone()),
                            is_positional,
                            spelling: Default::default(),
                        },
                        rhs.clone(),
                    )
                });
            if let Some(store) = atomic_store {
                return Ok((rest, store));
            }
            let assigned = super::written_assignment(
                Expr::Index {
                    target: Box::new(target),
                    index: Box::new(index_expr),
                    is_positional,
                    spelling,
                },
                rhs,
            );
            return Ok((rest, assigned));
        }
        return Err(PError::expected("assignment expression"));
    }

    let (r2, _) = ws(r)?;
    let prefix = match sigil {
        b'@' => "@",
        b'%' => "%",
        _ => "",
    };
    // .= mutating method call: $var .= method(args) => $var = $var.method(args)
    if let Some(stripped) = r2.strip_prefix(".=") {
        let (r, _) = ws(stripped)?;
        let name = format!("{}{}", prefix, var);
        let method_target = match sigil {
            b'@' => Expr::ArrayVar(var),
            b'%' => Expr::HashVar(var),
            _ => Expr::Var(var),
        };
        // Check for quoted method name: .="method"() or .='method'()
        if let Some((r_after_quote, qname)) = parse_called_quoted_method_name(r)? {
            // Quoted method names require parenthesized arguments
            let (r_after_quote, _) = ws(r_after_quote)?;
            let (rest, args) = if r_after_quote.starts_with('(') {
                let (r2, a) = crate::parser::primary::paren_call_args(r_after_quote)?;
                (r2, a)
            } else {
                (r_after_quote, vec![])
            };
            let method_expr = match qname {
                QuotedMethodName::Static(mname) => Expr::MethodCall {
                    target: Box::new(method_target),
                    name: Symbol::intern(&mname),
                    args,
                    modifier: None,
                    quoted: true,
                    sugar: false,
                },
                QuotedMethodName::Dynamic(name_expr) => Expr::DynamicMethodCall {
                    target: Box::new(method_target),
                    name_expr: Box::new(name_expr),
                    args,
                    modifier: None,
                    quoted: true,
                },
            };
            return Ok((
                rest,
                super::written_dotty_assignment(
                    crate::rakuast::dotty_assign::dot_assign_target(&name),
                    method_expr,
                ),
            ));
        }
        // Parse regular method name (`Int::abs` is a qualified one, #22962).
        let (r, method_name) =
            take_while1(r, |c: char| c.is_alphanumeric() || c == '_' || c == '-')?;
        let (r, method_name) = match r.strip_prefix("::") {
            Some(after) if after.starts_with(crate::parser::helpers::is_raku_identifier_start) => {
                let (r2, tail) =
                    crate::parser::primary::var::parse_qualified_ident_with_hyphens(after)?;
                (r2, format!("{method_name}::{tail}"))
            }
            _ => (r, method_name.to_string()),
        };
        let method_name = method_name.as_str();
        let r_before_ws = r;
        let (r, _) = ws(r)?;
        crate::parser::expr::precedence::term_adverb::refuse_signature(input, r)?;
        // Parse optional args in parens or colon-form
        let (rest, args) = if r.starts_with('(') {
            let (r, _) = parse_char(r, '(')?;
            let (r, _) = ws(r)?;
            if r.starts_with(')') {
                let (r, _) = parse_char(r, ')')?;
                (r, vec![])
            } else {
                let mut args = Vec::new();
                let (mut r, first) = expression_no_sequence(r)?;
                args.push(first);
                loop {
                    let (r2, _) = ws(r)?;
                    if !r2.starts_with(',') {
                        r = r2;
                        break;
                    }
                    let (r2, _) = ws(&r2[1..])?;
                    let (r2, next) = expression_no_sequence(r2)?;
                    args.push(next);
                    r = r2;
                }
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, ')')?;
                (r, args)
            }
        } else if r_before_ws.starts_with(':') && !r_before_ws.starts_with("::") {
            // Colon-arg syntax: .=method: arg, arg2 (no space before colon)
            parse_colon_args(r)?
        } else if r.starts_with(':') && !r.starts_with("::") {
            // Fake-infix adverb form: .=method :key<val> (space before colon)
            let mut args = Vec::new();
            let mut r_inner = r;
            while r_inner.starts_with(':') && !r_inner.starts_with("::") {
                if let Ok((r2, arg)) = crate::parser::primary::misc::colonpair_expr(r_inner) {
                    args.push(arg);
                    let (r3, _) = ws(r2)?;
                    r_inner = r3;
                } else {
                    break;
                }
            }
            (r_inner, args)
        } else {
            (r, vec![])
        };
        let method_expr = Expr::MethodCall {
            target: Box::new(method_target),
            name: Symbol::intern(method_name),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        };
        // Leave another `.=` for the assignment-expression parser. If the
        // postfix loop sees it here, it treats the first method result as the
        // next lvalue (`($x.uc) .= flip`) instead of threading the original
        // variable through the chained dot-assign operations.
        let (rest, method_expr) = super::absorb_dotty_call_adverbs(rest, method_expr)?;
        let assign = super::written_dotty_assignment(
            crate::rakuast::dotty_assign::dot_assign_target(&name),
            method_expr,
        );
        // Only the first method is the mutator: a further postfix applies to
        // the assignment's result (`$x .= uc.flip` stores `$x.uc`, then flips
        // what the assignment returns; rakudo's `.=` takes one method call).
        let (r_peek, _) = ws(rest)?;
        if r_peek.starts_with(".=") {
            return Ok((rest, assign));
        }
        return crate::parser::expr::postfix_expr_continue(rest, assign);
    }
    if let Some((stripped, op)) = parse_compound_assign_op(r2) {
        let (rest, _) = ws(stripped)?;
        // RHS precedence: the word-form loose logicals (`or=`, `and=`, `xor=`,
        // `orelse=`, `andthen=`, `notandthen=`) are LIST-assignment operators, so
        // their RHS absorbs the whole comma list (`$a or= 3, 4` => `$a or= (3,4)`).
        // All other compound ops are item-assignment: comma-blind RHS.
        let (rest, rhs) = if op.is_list_precedence() {
            parse_comma_or_expr(rest)?
        } else {
            // `try_parse_assign_expr` short-circuits a leading parenthesized
            // assignment (`($b = 2)`), stopping right after the `)`. But
            // `+=` (and friends) is item assignment -- looser than a
            // following tighter infix like `/` -- so `$a += ($b = 2) / 2`
            // must parse as `$a += (($b = 2) / 2)`. Only accept the shortcut
            // when nothing but a clean terminator follows the `)`;
            // otherwise fall back to the general expression grammar, which
            // reaches the same recognition through `paren_expr` and then
            // correctly continues the infix/postfix chain. See #6953.
            match assign_expr_before_word_logical(rest) {
                Ok((r, expr)) if !rest.starts_with('(') || paren_assign_rhs_is_complete(r) => {
                    (r, expr)
                }
                _ => item_assignment_value(rest)?,
            }
        };
        // Read the current value through the sigil-appropriate lvalue so `%h ,= %g`
        // / `@a ,= 3` treat the LHS as a Hash/Array container (not a scalar
        // `Var("h")`), letting the comma operator merge/append the two containers.
        let lhs_expr = match sigil {
            b'@' => Expr::ArrayVar(var),
            b'%' => Expr::HashVar(var),
            _ => Expr::Var(var),
        };
        crate::parser::expr::precedence::check_self_referential_assign(
            input,
            Some(char::from(sigil)),
            op,
        )?;
        return Ok((
            rest,
            super::written_compound_assignment(
                lhs_expr,
                op,
                crate::ast::parsed::CompoundMeta::Plain,
                rhs,
            )?,
        ));
    }
    if let Some((stripped, meta, op)) = parse_meta_compound_assign_op(r2) {
        let (rest, _) = ws(stripped)?;
        let (rest, rhs) = if (meta == "X" || meta == "Z") && op == "=" {
            // `X=` and `Z=` are list-assignment operators: their RHS includes
            // the full comma list, including when this expression is nested
            // in an initializer (`my @b = @a Z= 1, 2`).
            parse_assign_expr_or_comma(rest)?
        } else {
            match assign_expr_before_word_logical(rest) {
                Ok(r) => r,
                Err(_) => item_assignment_value(rest)?,
            }
        };
        let name = format!("{}{}", prefix, var);
        // For scalar variables with Z-meta, fall back to plain compound assignment
        // since scalar Zip on single values is equivalent to the base operator.
        // This avoids Z+ returning an array when assigning to a scalar.
        if meta == "Z"
            && sigil == b'$'
            && let Some(compound_op) = CompoundAssignOp::from_op_name(&op)
        {
            return Ok((
                rest,
                Expr::AssignExpr {
                    name,
                    expr: Box::new(compound_assigned_value_expr(
                        Expr::Var(var),
                        compound_op,
                        rhs,
                    )),
                    is_bind: false,
                },
            ));
        }
        let var_expr = match sigil {
            b'@' => Expr::ArrayVar(var),
            b'%' => Expr::HashVar(var),
            _ => Expr::Var(name.clone()),
        };
        // The reverse meta-op assignment `$x R op= $y` assigns to its RIGHT
        // operand (`$y = $y op $x`), so retarget the assignment to `rhs`.
        if meta == "R" {
            return Ok((rest, super::written_reverse_assignment(var_expr, &op, rhs)?));
        }
        // The expression-position twin of the statement rewrite in
        // `assign_stmt`: `X`/`Z` over an assignment infix accumulates into the
        // left cells in place, so it lowers to the `op=` spelling of `MetaOp`
        // (which the compiler turns into `OpCode::MetaOpAssign`, writing the
        // container back itself) rather than to `lhs = (lhs X op rhs)`. The
        // expression's value is the Seq of per-op results, which for `X`
        // differs from the mutated container -- `my $v = (@f X+= (10, 20))`
        // leaves `@f` `[31, 32]` and `$v` `(11, 31, 12, 32)`. See that comment
        // for why the old lowering was wrong.
        if (meta == "X" || meta == "Z") && op != "=" {
            return Ok((
                rest,
                Expr::MetaOp {
                    meta,
                    op: format!("{op}="),
                    left: Box::new(var_expr),
                    right: Box::new(rhs),
                },
            ));
        }
        if (meta == "X" || meta == "Z") && op == "=" {
            let kind = crate::ast::parsed::BracketedMeta::from_spelling(&meta)
                .ok_or_else(|| PError::expected("metaoperator"))?;
            return Ok((
                rest,
                super::written_meta_assignment(var_expr, kind, 0, op, rhs)?,
            ));
        }
        return Ok((
            rest,
            Expr::AssignExpr {
                name,
                expr: Box::new(Expr::MetaOp {
                    meta,
                    op,
                    left: Box::new(var_expr),
                    right: Box::new(rhs),
                }),
                is_bind: false,
            },
        ));
    }
    if let Some((stripped, meta, op)) = parse_bracket_meta_assign_op(r2) {
        let depth = r2.chars().take_while(|ch| *ch == '[').count();
        let (rest, _) = ws(stripped)?;
        let (rest, rhs) = match assign_expr_before_word_logical(rest) {
            Ok(r) => r,
            Err(_) => item_assignment_value(rest)?,
        };
        let name = format!("{}{}", prefix, var);
        let var_expr = match sigil {
            b'@' => Expr::ArrayVar(var),
            b'%' => Expr::HashVar(var),
            _ => Expr::Var(name),
        };
        // `($s [&infix:<~>]= "k")`; a plain name (`[&g]`) keeps its own node.
        if meta == "reduce"
            && let Some(callable) = super::bracket::infix_callable(&op)
            && !matches!(&callable, Expr::CodeVar(name) if !name.contains(':'))
        {
            let call = crate::rakuast::function_meta::assigned_value(&callable, &var_expr, rhs);
            return Ok((rest, super::written_assignment(var_expr, call)));
        }
        let kind = crate::ast::parsed::BracketedMeta::from_spelling(&meta)
            .ok_or_else(|| PError::expected("bracketed metaoperator"))?;
        let depth = u8::try_from(depth)
            .map_err(|_| PError::expected("a bracketed infix nested at most 255 levels"))?;
        return Ok((
            rest,
            super::written_meta_assignment(var_expr, kind, depth, op, rhs)?,
        ));
    }
    if let Some((stripped, op_name)) = parse_custom_compound_assign_op(r2) {
        let (rest, _) = ws(stripped)?;
        // RHS: no sequence for custom compound assign
        let (rest, rhs) = match assign_expr_before_word_logical(rest) {
            Ok(r) => r,
            Err(_) => item_assignment_value(rest)?,
        };
        let var_expr = match sigil {
            b'@' => Expr::ArrayVar(var),
            b'%' => Expr::HashVar(var),
            _ => Expr::Var(format!("{}{}", prefix, var)),
        };
        return Ok((
            rest,
            super::written_routine_compound_assignment(var_expr, op_name, rhs)?,
        ));
    }
    if let Some(stripped) = r2.strip_prefix("::=").or_else(|| r2.strip_prefix(":=")) {
        let (rest, _) = ws(stripped)?;
        let (rest, rhs) = match assign_expr_before_word_logical(rest) {
            Ok(r) => r,
            Err(_) => expression_no_word_logical(rest)?,
        };
        let (rest, rhs) = super::with_comma_list(rest, rhs)?;
        let name = format!("{}{}", prefix, var);
        return Ok((
            rest,
            Expr::AssignExpr {
                name,
                expr: Box::new(rhs),
                is_bind: true,
            },
        ));
    }
    if let Some((stripped, negate)) = super::strip_atomic_compound_assign(r2) {
        let (rest, _) = ws(stripped)?;
        let (rest, rhs) = match assign_expr_before_word_logical(rest) {
            Ok(r) => r,
            Err(_) => expression_no_word_logical(rest)?,
        };
        let name = format!("{}{}", prefix, var);
        return Ok((
            rest,
            super::atomic_compound_call(Expr::Var(name), rhs, negate),
        ));
    }
    // Check simple chained assignment: $var = ...
    if (r2.starts_with('=') && !r2.starts_with("==") && !r2.starts_with("=>"))
        || r2.starts_with("⚛=")
    {
        let atomic_rest = super::strip_atomic_store_assign(r2);
        let is_atomic = atomic_rest.is_some();
        let r3 = atomic_rest.unwrap_or_else(|| &r2[1..]);
        let (rest, _) = ws(r3)?;
        let (rest, rhs) = match assign_expr_before_word_logical(rest) {
            Ok(r) => r,
            Err(_) => {
                if sigil == b'@' || sigil == b'%' {
                    expression_no_word_logical(rest)?
                } else {
                    item_assignment_value(rest)?
                }
            }
        };
        let name = format!("{}{}", prefix, var);
        if is_atomic {
            return Ok((rest, crate::ast::atomic_op::store_var(name, rhs)));
        }
        let target = match sigil {
            b'@' => Expr::ArrayVar(var),
            b'%' => Expr::HashVar(var),
            _ => Expr::Var(var),
        };
        return Ok((rest, super::written_assignment(target, rhs)));
    }
    Err(PError::expected("assignment expression"))
}
