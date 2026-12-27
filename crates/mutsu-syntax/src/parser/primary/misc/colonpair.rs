use super::*;
use crate::ast::Expr;
use crate::parser::expr::expression;
use crate::parser::helpers::{split_angle_words, ws};
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::parser::primary::parse_call_arg_list;
use crate::parser::primary::var::parse_ident_with_hyphens;
use crate::parser::stmt::keyword;
use crate::symbol::Symbol;

/// Parse colonpair expressions: :$var, :@var, :%var, :name(expr), :name, :!name
/// A colonpair's parenthesized value may carry a statement modifier, exactly as
/// a plain parenthesized group may: `:title( S/(' ')$// given @e[0] ~ @e[1] )`
/// (Data::Dump::Tree, #7954), `:t(1, 2 if 0)`. Statement modifiers are looser
/// than the comma, so the modifier applies to the whole value -- the list form
/// included, which is why this runs after the separated-list loop rather than
/// per element. Without it the modifier keyword sat where the closing `)` was
/// expected and the entire argument list failed to parse.
///
/// `value` is the value parsed so far; the returned expression is either it
/// unchanged (no modifier follows) or it wrapped in the modifier.
fn colonpair_paren_value_tail(input: &str, value: Expr) -> PResult<'_, Expr> {
    let (rest, _) = ws(input)?;
    match crate::parser::primary::container::try_inline_modifier(rest, || value.clone()) {
        Some(result) => {
            let (rest, modified) = result?;
            let (rest, _) = ws(rest)?;
            Ok((rest, modified))
        }
        None => Ok((input, value)),
    }
}

pub fn colonpair_expr(input: &str) -> PResult<'_, Expr> {
    let r = input
        .strip_prefix(':')
        .filter(|r| !r.starts_with(':'))
        .ok_or_else(|| PError::expected("colonpair"))?;
    // :36<...> is a generic radix literal, not a colonpair.
    let digit_end = r
        .char_indices()
        .take_while(|(_, c)| crate::ucd::numeric::unicode_decimal_digit_value(*c).is_some())
        .last()
        .map(|(idx, c)| idx + c.len_utf8())
        .unwrap_or(0);
    if digit_end > 0 && r[digit_end..].starts_with('<') {
        return Err(PError::expected("generic radix literal"));
    }
    // `:2` / `:36` with no `<`, `(` or `[` body and no identifier after it is a
    // malformed radix literal — raku's "Malformed radix number". The identifier
    // exclusion is what keeps `:123name` (a numeric-value colonpair) parsing;
    // note a *combining mark* is not alphabetic, so `:7\x[308]a` lands here
    // exactly as raku's does (`roast/S02-literals/pairs.t`).
    //
    // Fatal, not a soft decline: with nothing left that could parse this text,
    // a soft error only loses the diagnosis to the parser's generic "Confused."
    if digit_end > 0 {
        let after = &r[digit_end..];
        let next_ch = after.chars().next();
        let is_ident_follow =
            next_ch.is_some_and(|c| c.is_alphabetic() || c == '_' || c == '-' || c == '\'');
        if !is_ident_follow
            && !after.starts_with('<')
            && !after.starts_with('(')
            && !after.starts_with('[')
        {
            return Err(PError::malformed("radix number", after));
        }
    }
    // :[ ... ]: itemized array literal — `:[]` is `$[]`, `:[1,2]` is `$[1,2]`
    // (integration/weird-errors.t 11 EVALs `say(;:[])`).
    if let Some(after_bracket) = r.strip_prefix('[') {
        let (inner, _) = ws_inner(after_bracket);
        if let Some(rest) = inner.strip_prefix(']') {
            return Ok((
                rest,
                Expr::Itemize(Box::new(Expr::BracketArray(Vec::new(), false))),
            ));
        }
        let mut items = Vec::new();
        let mut rest = inner;
        loop {
            let (r2, item) = expression(rest)?;
            items.push(item);
            let (r2, _) = ws_inner(r2);
            if let Some(r3) = r2.strip_prefix(',') {
                let (r3, _) = ws_inner(r3);
                if let Some(r4) = r3.strip_prefix(']') {
                    rest = r4;
                    break;
                }
                rest = r3;
            } else if let Some(r3) = r2.strip_prefix(']') {
                rest = r3;
                break;
            } else {
                return Err(PError::expected("']' closing itemized array colonpair"));
            }
        }
        return Ok((
            rest,
            Expr::Itemize(Box::new(Expr::BracketArray(items, false))),
        ));
    }
    // :{ ... }: typed hash literal (Hash[Mu,Any]).
    // Unlike bare { ... }, the colon prefix explicitly marks this as a hash,
    // so we always parse as a hash literal (never as a block).
    // Object hashes allow non-string keys (e.g., regex keys), so we use
    // expression-based parsing rather than the simple hash key heuristic.
    if let Some(after_brace) = r.strip_prefix('{') {
        let (inner, _) = ws_inner(after_brace);
        // Empty object hash: :{} — still a Mu-keyed object hash, so route
        // through the same object-hash node as the non-empty
        // form (a plain `Expr::Hash` would lose the key-type marking).
        if let Some(rest) = inner.strip_prefix('}') {
            return Ok((rest, crate::rakuast::object_hash_expr(Vec::new())));
        }
        return parse_object_hash_body(inner);
    }
    // :(...): signature literal.
    if let Some(mut r) = r.strip_prefix('(') {
        let (r2, _) = ws(r)?;
        // Preferred path: parse using the full parameter list parser.
        match crate::parser::stmt::parse_param_list_with_return_pub(r2) {
            Ok((r3, (param_defs, return_type))) => {
                let (r3, _) = ws(r3)?;
                if let Some(after) = r3.strip_prefix(')') {
                    crate::parser::stmt::sub::validate_signature_params(&param_defs, r2)?;
                    return Ok((after, signature_literal_expr(param_defs, return_type)));
                }
                // `:($x = 1 X 5)`
                if !param_defs.is_empty() && !r3.is_empty() {
                    return Err(PError::malformed("parameter", r3));
                }
            }
            Err(err) if err.is_fatal() => return Err(err),
            Err(_) => {
                if let Some(mistake) = crate::parser::stmt::sub::signature_mistake(r2) {
                    return Err(mistake);
                }
            }
        }

        // Fallback path: permissive parsing for legacy forms like :(:$a = True)
        // used in roast tests around Test::Assuming.
        r = r2;
        let mut items = Vec::new();
        if r.starts_with(')') {
            let (r, _) = parse_char(r, ')')?;
            return Ok((r, text_signature_expr(":()")));
        }
        loop {
            let mut item_input = r;
            if let Ok((after_type, _type_name)) = parse_ident_with_hyphens(r) {
                let (after_ws, _) = ws(after_type)?;
                if after_ws.starts_with(':') {
                    item_input = after_ws;
                }
            }
            let (r_item, mut item) = match colonpair_expr(item_input) {
                Ok(parsed) => parsed,
                Err(_) => match expression(item_input) {
                    Ok((r_expr, expr_item)) => {
                        let (r_chk, _) = ws(r_expr)?;
                        let valid_tail = r_chk.starts_with(',')
                            || r_chk.starts_with(')')
                            || keyword("is", r_chk).is_some()
                            || keyword("where", r_chk).is_some()
                            || r_chk.starts_with('=');
                        if valid_tail {
                            (r_expr, expr_item)
                        } else {
                            let (r_frag, frag) = parse_signature_fragment(item_input)?;
                            (r_frag, Expr::BareWord(frag))
                        }
                    }
                    Err(_) => {
                        let (r_frag, frag) = parse_signature_fragment(item_input)?;
                        (r_frag, Expr::BareWord(frag))
                    }
                },
            };
            let (mut r_next, _) = ws(r_item)?;
            while let Some(after_is) = keyword("is", r_next) {
                let (after_is, _) = ws(after_is)?;
                let (after_is, _trait_name) = parse_ident_with_hyphens(after_is)?;
                let (after_is, _) = ws(after_is)?;
                r_next = after_is;
            }
            if let Some(after_where) = keyword("where", r_next) {
                let (after_where, _) = ws(after_where)?;
                let (after_where, _constraint) = expression(after_where)?;
                let (after_where, _) = ws(after_where)?;
                r_next = after_where;
            }
            if let Some(after_eq) = r_next.strip_prefix('=')
                && let Expr::Binary { left, op, .. } = &item
                && *op == crate::token_kind::TokenKind::FatArrow
            {
                let (after_eq, _) = ws(after_eq)?;
                let (after_eq, value_expr) = expression(after_eq)?;
                item = Expr::Binary {
                    left: left.clone(),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(value_expr),
                    form: Default::default(),
                };
                let (after_eq, _) = ws(after_eq)?;
                r_next = after_eq;
            }
            items.push(item);
            if r_next.starts_with(',') {
                let (r_more, _) = parse_char(r_next, ',')?;
                let (r_more, _) = ws(r_more)?;
                r = r_more;
                continue;
            }
            let (r_end, _) = parse_char(r_next, ')')?;
            let rendered = items
                .iter()
                .map(render_signature_item)
                .collect::<Vec<_>>()
                .join(", ");
            let sig = format!(":({})", rendered);
            return Ok((r_end, text_signature_expr(&sig)));
        }
    }
    // :16(expr) — radix conversion shorthand (equivalent to UNBASE(16, expr))
    {
        let mut digit_end = 0;
        let mut base_clean = String::new();
        for c in r.chars() {
            let Some(dv) = crate::ucd::numeric::unicode_decimal_digit_value(c) else {
                break;
            };
            digit_end += c.len_utf8();
            base_clean.push(char::from_digit(dv, 10).unwrap());
        }
        if digit_end > 0 {
            let after_digits = &r[digit_end..];
            if let Some(after_paren) = after_digits.strip_prefix('(') {
                let base: u32 = base_clean.parse().unwrap_or(0);
                if !(2..=36).contains(&base) {
                    return Err(PError::expected("generic radix base 2..36"));
                }
                let (r_args, _) = ws(after_paren)?;
                let (r_args, mut args) = parse_call_arg_list(r_args)?;
                let (r_args, _) = ws(r_args)?;
                let (r_args, _) = parse_char(r_args, ')')?;
                let mut call_args = vec![Expr::Literal(crate::ast::Literal::int(base as i64))];
                call_args.append(&mut args);
                return Ok((
                    r_args,
                    Expr::spelled(
                        Expr::Call {
                            name: Symbol::intern("UNBASE"),
                            args: call_args,
                            listop: false,
                        },
                        || crate::ast::spelled::Spelling::RadixNumber,
                    ),
                ));
            }
            // :N[list] — radix list notation (equivalent to RADIX_LIST(N, list...))
            // The list form supports any base >= 2 (no 36 limit since digits are numeric values)
            if let Some(after_bracket) = after_digits.strip_prefix('[') {
                // The base is any Int, beyond u64 too (`:18446744073709551616[1,1]`).
                let base: num_bigint::BigInt = base_clean.parse().unwrap_or_default();
                if base >= num_bigint::BigInt::from(2) {
                    let (r_items, _) = ws(after_bracket)?;
                    let mut items = Vec::new();
                    let mut r_items = r_items;
                    while !r_items.starts_with(']') {
                        let (r2, item) = expression(r_items)?;
                        items.push(item);
                        let (r2, _) = ws(r2)?;
                        if r2.starts_with(',') {
                            let (r2, _) = parse_char(r2, ',')?;
                            let (r2, _) = ws(r2)?;
                            r_items = r2;
                        } else {
                            r_items = r2;
                        }
                    }
                    let (r_items, _) = parse_char(r_items, ']')?;
                    let base_expr = if let Ok(b) = i64::try_from(&base) {
                        Expr::Literal(crate::ast::Literal::int(b))
                    } else {
                        Expr::Literal(crate::ast::Literal::bigint(base))
                    };
                    let mut call_args = vec![base_expr];
                    call_args.extend(items);
                    return Ok((
                        r_items,
                        Expr::Call {
                            name: Symbol::intern("RADIX_LIST"),
                            args: call_args,
                            listop: false,
                        },
                    ));
                }
            }
        }
    }
    // :123name (numeric leading-value pair) => :name(123)
    // Handles ASCII digits and Unicode Nd (decimal digit) characters
    {
        let mut digit_end = 0;
        let mut numeric_value: Option<i64> = Some(0);
        let mut use_bigint = false;
        for c in r.chars() {
            let dv = if c.is_ascii_digit() {
                Some(c as u32 - '0' as u32)
            } else {
                crate::ucd::numeric::unicode_decimal_digit_value(c)
            };
            if let Some(d) = dv {
                if let Some(ref mut v) = numeric_value {
                    match v.checked_mul(10).and_then(|v2| v2.checked_add(d as i64)) {
                        Some(new_v) => *v = new_v,
                        None => use_bigint = true,
                    }
                }
                digit_end += c.len_utf8();
            } else {
                break;
            }
        }
        if digit_end > 0 && digit_end < r.len() {
            let digits_str = &r[..digit_end];
            let after_digits = &r[digit_end..];
            if let Ok((rest, name)) = parse_ident_with_hyphens(after_digits) {
                let val = if use_bigint {
                    // Parse as BigInt for numbers that overflow i64
                    // Collect decimal digit values and build the number string
                    let digit_string: String = digits_str
                        .chars()
                        .filter_map(|c| {
                            let dv = if c.is_ascii_digit() {
                                Some(c as u32 - '0' as u32)
                            } else {
                                crate::ucd::numeric::unicode_decimal_digit_value(c)
                            };
                            dv.map(|d| char::from_digit(d, 10).unwrap())
                        })
                        .collect();
                    if let Ok(n) = digit_string.parse::<num_bigint::BigInt>() {
                        crate::ast::Literal::bigint(n)
                    } else {
                        crate::ast::Literal::int(0)
                    }
                } else if let Some(n) = numeric_value {
                    crate::ast::Literal::int(n)
                } else {
                    crate::ast::Literal::int(0)
                };
                // The number is the value: `:69th($_)` gives a second one.
                if rest.starts_with(['(', '<', '[', '{']) {
                    return Err(PError::comp_adhoc(format!(
                        "Extra argument not allowed; pair already has argument of {digits_str}"
                    )));
                }
                return Ok((
                    rest,
                    Expr::Binary {
                        left: Box::new(Expr::Literal(crate::ast::Literal::str(name.to_string()))),
                        op: crate::token_kind::TokenKind::FatArrow,
                        right: Box::new(Expr::Literal(val)),
                        form: crate::ast::BinaryForm::ColonPairNumber,
                    },
                ));
            }
        }
    }
    // :!name (negated boolean pair)
    if let Some(after_bang) = r.strip_prefix('!') {
        let (rest, name) = parse_ident_with_hyphens(after_bang)?;
        // A negated pair may not carry an argument: `:!foo(3)` is
        // X::Syntax::NegatedPair ("Argument not allowed on negated pair").
        if rest.starts_with(['(', '<', '[', '{']) {
            return Err(negated_pair_value(name).or_at(&rest[1..]));
        }
        return Ok((
            rest,
            Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(name.to_string()))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(Expr::Literal(crate::ast::Literal::FALSE)),
                form: crate::ast::BinaryForm::ColonPairFalse,
            },
        ));
    }
    // :$var / :@var / :%var / :&var (autopair from variable, with twigil support)
    if r.starts_with('$') || r.starts_with('@') || r.starts_with('%') || r.starts_with('&') {
        let sigil = &r[..1];
        let after_sigil = &r[1..];
        // Handle $<name> / @<name> / %<name> capture variable twigils
        if (sigil == "$" || sigil == "@" || sigil == "%")
            && after_sigil.starts_with('<')
            && let Some(end) = after_sigil[1..].find('>')
        {
            let name = &after_sigil[1..1 + end];
            let rest = &after_sigil[1 + end + 1..];
            // `:@<fie>` / `:%<foe>` read the capture through the written sigil.
            let var_expr = match sigil {
                "$" => Expr::CaptureVar(name.to_string()),
                _ => Expr::named_capture_sigiled(name, if sigil == "@" { '@' } else { '%' }),
            };
            return Ok((
                rest,
                Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str(name.to_string()))),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(var_expr),
                    form: crate::ast::BinaryForm::ColonPairVariable,
                },
            ));
        }
        // `:&infix:<+>`: an operator's routine (#22962).
        if sigil == "&"
            && [
                "infix:",
                "prefix:",
                "postfix:",
                "circumfix:",
                "postcircumfix:",
                "term:",
            ]
            .iter()
            .any(|category| after_sigil.starts_with(category))
            && let Ok((rest, var_expr)) = crate::parser::primary::var::code_var(r)
        {
            let key = &after_sigil[..after_sigil.len() - rest.len()];
            return Ok((
                rest,
                Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str(key.to_string()))),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(var_expr),
                    form: crate::ast::BinaryForm::ColonPairVariable,
                },
            ));
        }
        // `:$::x` / `:@::Pkg::x`: the key is the name with its `::`.
        if after_sigil
            .strip_prefix("::")
            .is_some_and(|name| name.starts_with(crate::parser::helpers::is_raku_identifier_start))
        {
            let (rest, var_expr) = match sigil {
                "$" => crate::parser::primary::var::scalar_var(r)?,
                "@" => crate::parser::primary::var::array_var(r)?,
                "%" => crate::parser::primary::var::hash_var(r)?,
                _ => crate::parser::primary::var::code_var(r)?,
            };
            let key = &after_sigil[..after_sigil.len() - rest.len()];
            return Ok((
                rest,
                Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str(key.to_string()))),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(var_expr),
                    form: crate::ast::BinaryForm::ColonPairVariable,
                },
            ));
        }
        // Check for twigils: *, ?, ^, =, ~, :, !, .
        let (after_twigil, twigil) = if after_sigil.starts_with('*')
            || after_sigil.starts_with('?')
            || after_sigil.starts_with('^')
            || after_sigil.starts_with('=')
            || after_sigil.starts_with('~')
            || after_sigil.starts_with('!')
            || after_sigil.starts_with('.')
        {
            (&after_sigil[1..], &after_sigil[..1])
        } else if after_sigil.starts_with(':') && !after_sigil.starts_with("::") {
            (&after_sigil[1..], ":")
        } else {
            (after_sigil, "")
        };
        // `$0` is a capture, not a variable that can name a pair (`:$0`).
        if after_twigil.starts_with(|c: char| c.is_ascii_digit()) {
            return Err(PError::expected("variable name"));
        }
        let (mut rest, var_name) = parse_ident_with_hyphens(after_twigil)?;
        // Strip trailing ? or ! for adverb pair forms (:name? :name!)
        if twigil.is_empty() && (rest.starts_with('?') || rest.starts_with('!')) {
            rest = &rest[1..];
        }
        let key = var_name.to_string();
        let full_var_name = if twigil.is_empty() {
            var_name.to_string()
        } else {
            format!("{}{}", twigil, var_name)
        };
        let var_expr = match sigil {
            "$" => crate::ast::scalar_var_expr(full_var_name),
            "@" => Expr::ArrayVar(full_var_name),
            "%" => Expr::HashVar(full_var_name),
            // `:&.name` reads the accessor of a `has &.name` attribute, exactly
            // as the term `&.name` does (see `code_var`).
            "&" if twigil == "." => Expr::MethodCall {
                target: Box::new(Expr::BareWord("self".to_string())),
                name: Symbol::intern(var_name),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            },
            "&" => Expr::CodeVar(full_var_name),
            _ => unreachable!(),
        };
        return Ok((
            rest,
            Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(key))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(var_expr),
                form: crate::ast::BinaryForm::ColonPairVariable,
            },
        ));
    }
    // :name(expr) or :name (boolean true pair)
    let (rest, parsed_name) = parse_ident_with_hyphens(r)?;
    // Generated L10N roles keep named-argument translations in `named2str`,
    // because a named argument is a colonpair key rather than a bareword
    // term. Store the canonical key in the AST so named dispatch sees the
    // same name it would have seen in ordinary Raku source.
    let name = crate::parser::stmt::simple::l10n_named_alias(parsed_name)
        .unwrap_or_else(|| parsed_name.to_string());
    // No `?` / `!` suffix is consumed: `%h<a>:exists??1!!0` is `:exists`
    // followed by the `??` operator, and raku has no `:name?` colonpair.
    // A bare `:for` / `:if` is the pair `for => True` like any other name
    // (`C.new(:for)`).
    // Consume unspace between colonpair name and value: :foo\ ("bar")
    let rest = crate::parser::helpers::consume_unspace(rest);
    if let Some(after_paren) = rest.strip_prefix('(') {
        return crate::parser::unclosed::bracketed("parenthesized expression", rest, || {
            let (r, _) = ws(after_paren)?;
            // Handle empty parens: :name() → name => ()
            if let Some(r) = r.strip_prefix(')') {
                return Ok((
                    r,
                    Expr::Binary {
                        left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                        op: crate::token_kind::TokenKind::FatArrow,
                        right: Box::new(Expr::ArrayLiteral(Vec::new())),
                        form: crate::ast::BinaryForm::ColonPairValue,
                    },
                ));
            }
            let (r, first) = expression(r)?;
            let (r, _) = ws(r)?;
            // Check for separated list: :name(a, b, ...) or :name(a; b; ...) or :name(a,)
            if r.starts_with(',') || (r.starts_with(';') && !r.starts_with(";;")) {
                // `:shape(2;2)`, `:s(1,2;3)`: each `;` section is an element, as in
                // a parenthesized list (`finalize_paren_sections`).
                let mut sections = Vec::new();
                let mut items = vec![first];
                let mut saw_semicolon = false;
                let mut r = r;
                while r.starts_with(',') || (r.starts_with(';') && !r.starts_with(";;")) {
                    let sep = if r.starts_with(',') { ',' } else { ';' };
                    let (r2, _) = parse_char(r, sep)?;
                    let (r2, _) = ws(r2)?;
                    if sep == ';' {
                        saw_semicolon = true;
                        sections.push(std::mem::take(&mut items));
                    }
                    // Trailing separator: :name(a,) / :name(a;)
                    if r2.starts_with(')') {
                        r = r2;
                        break;
                    }
                    let (r2, next) = expression(r2)?;
                    let (r2, _) = ws(r2)?;
                    items.push(next);
                    r = r2;
                }
                let list = if saw_semicolon {
                    crate::parser::primary::container::finalize_paren_sections(
                        sections, items, true,
                    )
                } else {
                    crate::parser::list_or_feed(items)
                };
                let (r, value) = colonpair_paren_value_tail(r, list)?;
                let (r, _) = parse_char(r, ')')?;
                return Ok((
                    r,
                    Expr::Binary {
                        left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                        op: crate::token_kind::TokenKind::FatArrow,
                        right: Box::new(value),
                        form: crate::ast::BinaryForm::ColonPairValue,
                    },
                ));
            }
            let (r, value) = colonpair_paren_value_tail(r, first)?;
            let (r, _) = parse_char(r, ')')?;
            Ok((
                r,
                Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(value),
                    form: crate::ast::BinaryForm::ColonPairValue,
                },
            ))
        });
    }
    // :name[items] (array-valued colonpair)
    if rest.starts_with('[') {
        return crate::parser::unclosed::bracketed("array composer", rest, || {
            let (r, _) = parse_char(rest, '[')?;
            let (r, _) = ws(r)?;
            let mut items = Vec::new();
            // Track a trailing comma: `:name[X,]` is an itemized 1-list (the element
            // is not flattened, so a single-pair Hash stays a Hash), matching a plain
            // `[X,]` literal. Without it, `:name[X]` flattens the element in list
            // context (a single-pair Hash collapses to a Pair) — see the
            // `single_with_trailing_comma` branch in `compile_expr_bracket_array`.
            let mut trailing_comma = false;
            let mut r = r;
            while !r.starts_with(']') {
                // A run of adjacent colonpairs (`:name[:a :b]`) holds every pair, as
                // in a plain `[:a :b]`; `expression` would read `:b` as an adverb.
                let (r2, item) = match crate::parser::primary::container::colonpair_run_item(r, ']')
                {
                    Some(parsed) => parsed,
                    None => expression(r)?,
                };
                items.push(item);
                let (r2, _) = ws(r2)?;
                if r2.starts_with(',') {
                    let (r2, _) = parse_char(r2, ',')?;
                    let (r2, _) = ws(r2)?;
                    r = r2;
                    trailing_comma = true;
                } else {
                    r = r2;
                    trailing_comma = false;
                }
            }
            let (r, _) = parse_char(r, ']')?;
            Ok((
                r,
                Expr::Binary {
                    left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                    op: crate::token_kind::TokenKind::FatArrow,
                    right: Box::new(Expr::BracketArray(items, trailing_comma)),
                    form: crate::ast::BinaryForm::ColonPairBracketed,
                },
            ))
        });
    }
    // :name{ ... } (block/hash-valued colonpair)
    if rest.starts_with('{') {
        let (r, block_or_hash) = block_or_hash_expr(rest)?;
        return Ok((
            r,
            Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(block_or_hash),
                form: crate::ast::BinaryForm::ColonPairBracketed,
            },
        ));
    }
    // :name<value> (angle-bracket colonpair, equivalent to :name("value")).
    // A tightly-bound `<...>` is always the colonpair value — including `<=>` /
    // `<=foo>` (`name => '='` / `name => '=foo'`), which Rakudo also reads this
    // way, never as the `<=`/`<=>` infix (those need surrounding space).
    if rest.starts_with('<') && !rest.starts_with("<<") {
        let inner = &rest[1..];
        let close = crate::parser::primary::container::find_nested_angle_close_pub(inner);
        if close.is_none() {
            crate::parser::unclosed::quote("quote words", inner);
        }
        if let Some(close) = close {
            let content = &inner[..close];
            let r = &inner[close + 1..];
            let words = split_angle_words(content);
            if words.is_empty() {
                // `:name<>` means `name => ()` (an empty list), NOT a null string.
                // Raku emits a compile-time "Potential difficulties" warning unless
                // the lexical `no worries` pragma is in effect.
                if !crate::parser::stmt::simple::worries_suppressed() {
                    crate::parser::add_parse_warning(
                        format!(
                            "Pair with <> really means an empty list, not null string; \
                             use :{name}('') to represent the null string, \
                             or :{name}() to represent the empty list more accurately"
                        ),
                        crate::parser::primary::current_line_number(rest),
                    );
                }
                return Ok((
                    r,
                    Expr::Binary {
                        left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                        op: crate::token_kind::TokenKind::FatArrow,
                        right: Box::new(Expr::ArrayLiteral(Vec::new())),
                        form: crate::ast::BinaryForm::ColonPairValue,
                    },
                ));
            }
            if !words.is_empty() {
                let val_expr = if words.len() == 1 {
                    Expr::Literal(crate::parser::angle_word_literal(words[0]))
                } else {
                    Expr::ArrayLiteral(
                        words
                            .into_iter()
                            .map(|w| Expr::Literal(crate::parser::angle_word_literal(w)))
                            .collect(),
                    )
                };
                return Ok((
                    r,
                    Expr::Binary {
                        left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                        op: crate::token_kind::TokenKind::FatArrow,
                        right: Box::new(val_expr),
                        form: crate::ast::BinaryForm::ColonPairBracketed,
                    },
                ));
            }
        }
    }
    // :name«words» (French-quote colonpair, equivalent to :name(«words»))
    if rest.starts_with('\u{00AB}') {
        // The term form keeps the raw text for the RakuAST boundary
        // (`ColonPair::Value(value => QuotedString(<quotewords val>))`).
        let (r, val_expr) = crate::parser::primary::container::french_quote_term(rest)?;
        return Ok((
            r,
            Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(val_expr),
                form: crate::ast::BinaryForm::ColonPairBracketed,
            },
        ));
    }
    // :name<<words>> (double-angle colonpair, equivalent to :name(<<words>>))
    if rest.starts_with("<<") {
        let (r, val_expr) = crate::parser::primary::container::double_angle_term(rest)?;
        return Ok((
            r,
            Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
                op: crate::token_kind::TokenKind::FatArrow,
                right: Box::new(val_expr),
                form: crate::ast::BinaryForm::ColonPairBracketed,
            },
        ));
    }
    // :name (boolean true)
    Ok((
        rest,
        Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(name))),
            op: crate::token_kind::TokenKind::FatArrow,
            right: Box::new(Expr::Literal(crate::ast::Literal::TRUE)),
            form: crate::ast::BinaryForm::ColonPairTrue,
        },
    ))
}

/// Wrap a bare colonpair statement expression in `Expr::LiteralSrc` so a
/// sink-context "Useless use of ..." warning echoes the colonpair form
/// (`:foo(42)`) the user wrote rather than the canonical `foo => 42` fatarrow
/// rendering that the parsed `Binary { FatArrow }` would otherwise produce.
///
/// A colonpair `:name(value)` parses to the same `Binary { Str => value }` AST as
/// the fatarrow `name => value`, so the only way to recover the original syntax
/// for the warning is the consumed `source`. Mirroring
/// [`wrap_divergent_literal`](crate::parser::primary::number::wrap_divergent_literal), this is applied ONLY at the bare
/// expression-statement level (the sink-warn position) and only to a
/// fully-constant colonpair, so the `LiteralSrc` never leaks into named-argument
/// binding, hashes, or signatures, where downstream passes pattern-match the
/// plain `Binary { FatArrow }`.
pub fn wrap_colonpair_sink_source(expr: Expr, source: &str) -> Expr {
    let trimmed = source.trim();
    // Only a single leading `:` marks a colonpair; `::Foo => 1` (package lookup)
    // and `foo => 42` (fatarrow) must pass through untouched.
    if !trimmed.starts_with(':') || trimmed.starts_with("::") {
        return expr;
    }
    if let Expr::Binary {
        left, op, right, ..
    } = &expr
        && *op == crate::token_kind::TokenKind::FatArrow
        && let Expr::Literal(lit) = left.as_ref()
        && let crate::ast::LitView::Str(key) = lit.view()
    {
        // Only a constant-valued colonpair carries a fully-known value; a
        // non-literal value (`:foo($x)`) stays a `Binary` and renders via the
        // generic operator path.
        let val = match right.as_ref() {
            Expr::Literal(v) | Expr::LiteralSrc(v, _) => v.clone(),
            _ => return expr,
        };
        return Expr::LiteralSrc(
            crate::ast::Literal::pair(key.to_string(), val),
            trimmed.into(),
        );
    }
    expr
}

// ast-walkers: allow -- renders a signature item back to source text
fn render_signature_item(expr: &Expr) -> String {
    match expr {
        Expr::BareWord(name) => name.clone(),
        Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) => {
            expr.sigiled_var_name().unwrap_or_default()
        }
        Expr::Binary {
            left, op, right, ..
        } if *op == crate::token_kind::TokenKind::FatArrow => {
            if let Expr::Literal(lit) = left.as_ref()
                && let crate::ast::LitView::Str(name) = lit.view()
            {
                match right.as_ref() {
                    Expr::Var(v) if v.as_str() == name => format!(":${}", name),
                    Expr::Literal(rl) if matches!(rl.view(), crate::ast::LitView::Bool(true)) => {
                        format!(":${}", name)
                    }
                    other => format!(":${} = {}", name, render_signature_item(other)),
                }
            } else {
                "...".to_string()
            }
        }
        Expr::Literal(v) => match v.view() {
            crate::ast::LitView::Str(s) => format!("\"{}\"", s.replace('"', "\\\"")),
            _ => v.to_string_value(),
        },
        Expr::AnonSub { .. } => "{ ... }".to_string(),
        _ => "...".to_string(),
    }
}

fn parse_signature_fragment(input: &str) -> PResult<'_, String> {
    let mut depth_paren = 0usize;
    let mut depth_bracket = 0usize;
    let mut depth_brace = 0usize;
    let mut in_single = false;
    let mut in_double = false;
    let mut escape = false;
    for (idx, ch) in input.char_indices() {
        if in_single {
            if ch == '\'' && !escape {
                in_single = false;
            }
            escape = ch == '\\' && !escape;
            continue;
        }
        if in_double {
            if ch == '"' && !escape {
                in_double = false;
            }
            escape = ch == '\\' && !escape;
            continue;
        }
        match ch {
            '\'' => in_single = true,
            '"' => in_double = true,
            '(' => depth_paren += 1,
            ')' => {
                if depth_paren == 0 && depth_bracket == 0 && depth_brace == 0 {
                    let frag = input[..idx].trim();
                    if frag.is_empty() {
                        return Err(PError::expected("signature item"));
                    }
                    return Ok((&input[idx..], frag.to_string()));
                }
                depth_paren = depth_paren.saturating_sub(1);
            }
            '[' => depth_bracket += 1,
            ']' => depth_bracket = depth_bracket.saturating_sub(1),
            '{' => depth_brace += 1,
            '}' => depth_brace = depth_brace.saturating_sub(1),
            ',' if depth_paren == 0 && depth_bracket == 0 && depth_brace == 0 => {
                let frag = input[..idx].trim();
                if frag.is_empty() {
                    return Err(PError::expected("signature item"));
                }
                return Ok((&input[idx..], frag.to_string()));
            }
            _ => {}
        }
    }
    let frag = input.trim();
    if frag.is_empty() {
        return Err(PError::expected("signature item"));
    }
    Ok(("", frag.to_string()))
}

/// Parse the body of an object hash `:{ ... }`.
/// Object hashes allow arbitrary expression keys (e.g., regex), so we parse
/// each entry using full expression parsing and keep the entries as the object-hash node —
/// the runtime builds a `Mu`-keyed object hash
/// (`.WHICH`-keyed, key objects preserved), matching raku's `Hash[Mu,Mu]`.
fn parse_object_hash_body(input: &str) -> PResult<'_, Expr> {
    let mut args = Vec::new();
    let mut rest = input;
    loop {
        let (r, _) = ws_inner(rest);
        if let Some(rest) = r.strip_prefix('}') {
            return Ok((rest, crate::rakuast::object_hash_expr(args)));
        }

        // Parse each entry as a full expression (which handles `expr => expr` as
        // a fat arrow binary). This allows regex keys like `rx/.../ => "..."`.
        let (r, item) = expression(r)?;
        args.push(item);

        let (r, _) = ws_inner(r);
        if let Some(stripped) = r.strip_prefix(',') {
            rest = stripped;
        } else if let Some(stripped) = r.strip_prefix(';') {
            rest = stripped;
        } else {
            rest = r;
        }
    }
}

/// Whether any parameter (or sub-signature parameter) carries a trait the
/// signature machinery does not know, i.e. one a user `trait_mod:<is>` may handle.
/// The expression a `:(...)` signature literal with these parameters stands
/// for: the one construction the parser and the RakuAST lowering of a
/// `FakeSignature` share.
///
/// A plain literal is a constant `Signature` value. A literal whose parameters
/// carry code or custom traits is built at run time from an empty routine
/// carrying the same parameters (`AnonSubParams.signature`, recognized again
/// by `ast::signature_bind::run_time_signature_literal`):
/// - a `where` clause or computed default reads names of the scope the
///   literal is written in, which a constant has no scope for; the routine
///   closes over that scope as any block does, and `ACCEPTS` binds through
///   it (#18570);
/// - a custom parameter trait (`:(Int $x is tagged)`) is applied by a user
///   `trait_mod:<is>` when the signature is built, and its effect
///   (`$param does Role`) cannot exist in a constant (#12205).
// Cost: O(p), p = the parameters, sub-signatures included.
pub fn signature_literal_expr(
    param_defs: Vec<crate::ast::ParamDef>,
    return_type: Option<String>,
) -> Expr {
    if has_custom_param_trait(&param_defs)
        || crate::ast::param_display::params_carry_code(&param_defs)
        // The routine form carries the parameter to the check that refuses it.
        || param_defs
            .iter()
            .any(|p| crate::ast::param_display::refused_quantifier(p).is_some())
    {
        return crate::ast::signature_bind::signature_of_routine(param_defs, return_type);
    }
    // No interpreter is available at parse time, so a user-declared subset
    // parameter type in a bare `:(...)` signature literal is left unresolved
    // (see resolve_subset_base in value/signature.rs).
    match crate::parse_hooks::make_signature(&param_defs, return_type.clone()) {
        Some(sig) => crate::ast::Expr::Host(sig),
        // A tool that only parses keeps the routine form above.
        None => crate::ast::signature_bind::signature_of_routine(param_defs, return_type),
    }
}

/// A signature literal that only renders as `text`; a plain string with no
/// runtime to build the object.
// Cost: O(|text|).
fn text_signature_expr(text: &str) -> Expr {
    match crate::parse_hooks::make_text_signature(text) {
        Some(sig) => Expr::Host(sig),
        None => Expr::Literal(crate::ast::Literal::str_from(text)),
    }
}

fn has_custom_param_trait(params: &[crate::ast::ParamDef]) -> bool {
    params.iter().any(|p| {
        p.traits
            .iter()
            .any(|t| !crate::parser::is_builtin_param_trait(t))
            || p.sub_signature
                .as_deref()
                .is_some_and(has_custom_param_trait)
    })
}

/// `:!name<...>`: the `X::Syntax::NegatedPair` of a negated pair with a value.
pub fn negated_pair_value(name: &str) -> PError {
    let message = format!("Argument not allowed on negated pair with key '{}'", name);
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert("key", crate::ast::compile_error::ErrAttr::str_from(name));
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::NegatedPair"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(ex))
}
