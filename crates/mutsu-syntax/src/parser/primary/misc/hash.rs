use super::*;
use crate::ast::Expr;
use crate::parser::expr::{expression, expression_no_feed};
use crate::parser::fat_arrow::FatArrow;
use crate::parser::helpers::split_angle_words;
use crate::parser::parse_result::{MISSING_BLOCK, PError, PResult, parse_char};
use crate::parser::primary::string::{double_quoted_string, single_quoted_string};

/// Parse hash literal body: key => val, :name(val), ... }
///
/// `None` when an operator looser than `=>` follows a pair: `{ a => 1 ==> f() }`
/// holds a feed and `{ a => 1 X 2 }` a cross, not a list of pairs, so the
/// braces are a block; so are they around several statements (`{ a => 1; 2 }`).
// Cost: O(n), n = length of the body.
pub fn parse_hash_literal_body(input: &str) -> PResult<'_, Option<Expr>> {
    let mut pairs = Vec::new();
    let mut spread_args = Vec::new();
    let mut rest = input;
    let mut pending_key: Option<String> = None;
    // After a bare element (`{ a => 1, $k, 2 }`) every element stays where it
    // was written: the composer hashes the list, pairing its elements in order.
    let mut positional = false;
    // The value of a pair was read, and no separator after it.
    let mut after_value = false;
    loop {
        let (mut r, _) = ws_inner(rest);
        // `{ a => 1; }`: a `;` in front of the brace separates nothing.
        if after_value && let Some(end) = r.strip_prefix(';') {
            let (end, _) = ws_inner(end);
            if end.starts_with('}') {
                r = end;
            }
        }
        if crate::parser::expr::starts_with_feed(r) || (after_value && !ends_element(r)) {
            return Ok((r, None));
        }
        after_value = false;
        // The unit ends inside the braces.
        if r.is_empty() {
            return Err(PError::fatal_at(MISSING_BLOCK.to_string(), r));
        }
        if positional && !r.starts_with('}') {
            let written = r;
            let (r, item) = expression_no_feed(r)?;
            if is_list_infix(written, &item) {
                return Ok((r, None));
            }
            spread_args.push(item);
            rest = skip_separator(r);
            continue;
        }
        if let Some(rest) = r.strip_prefix('}') {
            if pending_key.is_some() {
                return Err(PError::expected("hash value"));
            }
            if spread_args.is_empty() {
                return Ok((
                    rest,
                    Some(Expr::Hash(pairs, crate::ast::HashSpelling::Composer)),
                ));
            }
            // `spread_args` already holds the pairs that came before each spread, in
            // source order; only the trailing pairs are left in `pairs`. A
            // composer with a non-pair element hashes the list of its elements
            // (`.hash`, raku's `Circumfix::HashComposer`), never the
            // user-visible `&hash` by name (#18079).
            let mut elements = spread_args;
            elements.extend(hash_args_from_pairs(pairs));
            return Ok((
                rest,
                Some(Expr::Contextualizer {
                    kind: crate::ast::ContextKind::HashComposer,
                    inner: Box::new(Expr::ArrayLiteral(elements)),
                }),
            ));
        }

        // Try colon pair syntax: :name(expr), :name, :!name, :$var, etc.
        let colon_pair = if r.starts_with(':') && !r.starts_with("::") {
            if pending_key.is_some() {
                return Err(PError::expected("hash value"));
            }
            let (after, entry) = parse_colon_pair_entry(r)?;
            let (after, _) = ws_inner(after);
            // `{ :a => 3 }`: the pair `:a` is the key, which the general
            // expression below reads.
            (!after.starts_with_fat_arrow()).then_some((after, entry))
        } else {
            None
        };
        if let Some((r_after_value, entry)) = colon_pair {
            pairs.push(entry);
            if let Some(stripped) = r_after_value.strip_prefix(',') {
                rest = stripped;
            } else {
                rest = r_after_value;
                after_value = true;
            }
            continue;
        }

        if let Some(key) = pending_key.take() {
            let (r, val) = expression_no_feed(r)?;
            pairs.push((key, Some(val)));
            let (r, _) = ws_inner(r);
            if let Some(stripped) = r.strip_prefix(',') {
                rest = stripped;
            } else if let Some(stripped) = r.strip_prefix(';') {
                rest = stripped;
            } else {
                rest = r;
            }
            continue;
        }

        if let Ok((r_key, (key, written))) = parse_simple_hash_key(r) {
            let (after_key, _) = ws_inner(r_key);
            // `{ pi` and `=> 2 }` on the next line: the key is the term's value.
            let is_key = written.is_some() || r_key.quotes_word_before();
            if let Some(after_arrow) = after_key.after_fat_arrow().filter(|_| is_key) {
                if written.is_none() {
                    crate::parser::fat_arrow::require_value(r_key)?;
                }
                let (after_arrow, _) = ws_inner(after_arrow);
                let (r_val, val) = pair_value(after_arrow, written.is_none())?;
                let val = match &written {
                    Some((written, form)) => written_key_value(written, val, *form),
                    None => val,
                };
                pairs.push((key, Some(val)));
                let (r_val, _) = ws_inner(r_val);
                if let Some(stripped) = r_val.strip_prefix(',') {
                    rest = stripped;
                } else {
                    rest = r_val;
                    after_value = true;
                }
                continue;
            }

            // A bare key only stands alone when the element ends right here
            // (`{ a, 1 }`). Otherwise it is the start of a larger expression —
            // `{ 'a' ~ 'b' => 1 }` is one pair with a computed key, not the key
            // `a` followed by `~ 'b' => 1` — so fall through to the general
            // expression parse below. `R=>` (the reverse fatarrow metaop) needs
            // the same treatment.
            if (after_key.starts_with([',', ';', '}']) || after_key.is_empty()) && written.is_some()
            {
                // `{ a => 1, "b", 2 }`: a quoted or numeric element is a bare
                // element as written, not the key of the next one.
                spread_args.extend(hash_args_from_pairs(std::mem::take(&mut pairs)));
                positional = true;
                continue;
            }
            // `{ a => 1, p }`: a word alone is a term (a call, a type), as it
            // is in any other list.
            if after_key.starts_with([',', ';', '}']) || after_key.is_empty() {
                spread_args.extend(hash_args_from_pairs(std::mem::take(&mut pairs)));
                positional = true;
                continue;
            }
        }

        let written = r;
        let (r, item) = expression_no_feed(r)?;
        if is_list_infix(written, &item) {
            return Ok((r, None));
        }
        match item {
            Expr::HashVar(name) => {
                spread_args.extend(hash_args_from_pairs(std::mem::take(&mut pairs)));
                spread_args.push(Expr::HashVar(name));
            }
            Expr::Unary {
                op: crate::token_kind::TokenKind::Pipe,
                expr,
                ..
            } => {
                spread_args.extend(hash_args_from_pairs(std::mem::take(&mut pairs)));
                spread_args.push(Expr::Unary {
                    op: crate::token_kind::TokenKind::Pipe,
                    expr,
                    word: false,
                });
            }
            other => {
                if let Some((key, val)) = hash_pair_from_expr(&other)? {
                    pairs.push((key, Some(val)));
                } else if let Expr::ArrayLiteral(elems) = &other {
                    // Flatten word lists like <a b c d> into pairs: a => "b", c => "d"
                    let mut i = 0;
                    while i + 1 < elems.len() {
                        let key = hash_key_from_expr(elems[i].clone())?;
                        pairs.push((key, Some(elems[i + 1].clone())));
                        i += 2;
                    }
                    if i < elems.len() {
                        // Odd element becomes a pending key
                        pending_key = Some(hash_key_from_expr(elems[i].clone())?);
                    }
                } else if matches!(other, Expr::Literal(_) | Expr::BareWord(_)) {
                    pending_key = Some(hash_key_from_expr(other)?);
                } else {
                    // A complex expression that is neither a `=>` pair nor a
                    // simple key (e.g. a ternary `$x ?? :$x !! ()` used as a
                    // hash element) is a BARE element: raku flattens it into the
                    // initializer (warning about odd counts only at runtime).
                    // Route it through the hash() builder via spread_args instead
                    // of failing with "expected hash key".
                    spread_args.extend(hash_args_from_pairs(std::mem::take(&mut pairs)));
                    spread_args.push(other);
                    positional = true;
                }
            }
        }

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

/// The value of a pair, which stops before the list infixes and the
/// word-logicals. `quoted_key`: the key is a word, not a term.
// Cost: O(n), n = length of the value.
fn pair_value(input: &str, quoted_key: bool) -> PResult<'_, Expr> {
    let (rest, value) = if quoted_key {
        crate::parser::expr::quoted_pair_value(input)?
    } else {
        crate::parser::expr::parse_fat_arrow_value(input)?
    };
    Ok((
        rest,
        crate::parser::expr::wrap_finished_expr_at(value, input, rest),
    ))
}

/// Whether `item`, read from `input`, is a list infix without parentheses
/// (`2 X 3`, `2 ... 5`): it is looser than the comma, so what is in the braces
/// is no list.
// Cost: O(1) for most expressions; O(n), n = length of a list infix.
fn is_list_infix(input: &str, item: &Expr) -> bool {
    // `1 R=> 2` is a pair.
    if matches!(item.peel_spelled(), Expr::MetaOp { op, .. } if crate::op_names::canonical_infix(op) == "=>")
    {
        return false;
    }
    matches!(
        item.peel_spelled(),
        Expr::Binary {
            op: crate::token_kind::TokenKind::DotDotDot
                | crate::token_kind::TokenKind::DotDotDotCaret,
            ..
        }
    ) || crate::parser::expr::precedence::top_list_infix(input, item).is_some()
}

/// Whether no operator follows a pair at `rest`: the composer ends, or another
/// colonpair stands next to it (`{ :a :b }`).
// Cost: O(1).
fn ends_element(rest: &str) -> bool {
    rest.is_empty() || rest.starts_with(['}', ':'])
}

/// The input after an element's `,` / `;` separator, or after the element
/// when none follows.
// Cost: O(w), w = whitespace skipped.
fn skip_separator(input: &str) -> &str {
    let (r, _) = ws_inner(input);
    r.strip_prefix([',', ';']).unwrap_or(r)
}

fn hash_args_from_pairs(pairs: Vec<(String, Option<Expr>)>) -> Vec<Expr> {
    pairs
        .into_iter()
        .map(|(key, val_opt)| Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(key))),
            op: crate::token_kind::TokenKind::FatArrow,
            right: Box::new(val_opt.unwrap_or(Expr::Literal(crate::ast::Literal::NIL))),
            form: Default::default(),
        })
        .collect()
}

/// A literal hash key: its string, and, unless it is a bare identifier, the
/// key as written with the form of its pair (`"a"` is a `QuotedKey`, `1` an
/// ordinary `Infix` over an `Int`).
type SimpleHashKey = (String, Option<(Expr, crate::ast::BinaryForm)>);

fn parse_simple_hash_key(input: &str) -> PResult<'_, SimpleHashKey> {
    use crate::ast::BinaryForm;
    if let Ok((r, name)) = crate::parser::stmt::ident_pub(input) {
        return Ok((r, (name, None)));
    }
    if let Ok((r, Expr::Literal(lit))) = crate::parser::primary::number::integer(input)
        && let crate::ast::LitView::Int(n) = lit.view()
    {
        let key = n.to_string();
        return Ok((r, (key, Some((Expr::Literal(lit), BinaryForm::Infix)))));
    }
    if let Ok((r, Expr::Literal(lit))) = crate::parser::primary::number::integer(input)
        && let crate::ast::LitView::BigInt(n) = lit.view()
    {
        let key = n.to_string();
        return Ok((r, (key, Some((Expr::Literal(lit), BinaryForm::Infix)))));
    }
    if let Ok((r, Expr::Literal(lit))) =
        single_quoted_string(input).or_else(|_| double_quoted_string(input))
        && let crate::ast::LitView::Str(s) = lit.view()
    {
        let key = s.to_string();
        return Ok((r, (key, Some((Expr::Literal(lit), BinaryForm::QuotedKey)))));
    }
    Err(PError::expected("hash key"))
}

fn hash_key_from_expr(expr: Expr) -> Result<String, PError> {
    match expr {
        // Hash storage currently uses string keys; accept literal keys broadly and
        // normalize using Raku stringification semantics.
        Expr::Literal(v) => Ok(v.to_string_value()),
        Expr::BareWord(name) => Ok(name),
        _ => Err(PError::expected("hash key")),
    }
}

/// The value of a hash-literal entry, marked with its key as written when the
/// key is not a bare identifier (`"a" => 1`, `1 => 2`): the entry keeps only
/// the key's string, and RakuAST keeps the written key.
// Cost: O(1).
fn written_key_value(key: &Expr, value: Expr, form: crate::ast::BinaryForm) -> Expr {
    use crate::ast::BinaryForm;
    let written = match form {
        BinaryForm::QuotedKey => true,
        BinaryForm::Infix => matches!(key, Expr::Literal(v) if v.as_str().is_none()),
        _ => false,
    };
    if !written {
        return value;
    }
    Expr::spelled(value, || crate::ast::spelled::Spelling::HashPairKey {
        key: Box::new(key.clone()),
        form,
    })
}

// ast-walkers: allow -- matches the shape of one hash-literal entry, through pair markers
fn hash_pair_from_expr(expr: &Expr) -> Result<Option<(String, Expr)>, PError> {
    match expr {
        Expr::Binary {
            left,
            op: crate::token_kind::TokenKind::FatArrow,
            right,
            form,
        } => match hash_key_from_expr((**left).clone()) {
            Ok(key) => Ok(Some((
                key,
                written_key_value(left, (**right).clone(), *form),
            ))),
            // A key that is not a compile-time literal (e.g. an interpolated
            // string `"{ $_ }B" => …`) cannot be stored as a static key; return
            // `None` so the caller routes the whole `=>` pair through the
            // runtime `hash()` builder, which evaluates the key when it runs.
            Err(_) => Ok(None),
        },
        // R=> (reverse fat arrow): `1 R=> "a"` → key="a", value=1
        Expr::MetaOp {
            meta,
            op,
            left,
            right,
        } if meta == "R" && crate::op_names::canonical_infix(op) == "=>" => {
            match hash_key_from_expr((**right).clone()) {
                Ok(key) => Ok(Some((key, (**left).clone()))),
                Err(_) => Ok(None),
            }
        }
        // A word that the arrow does not quote (`{ E::a => 1 }`) is a term, whose
        // value is the key.
        Expr::PositionalPair(inner) if matches!(&**inner, Expr::Binary { left, .. } if matches!(**left, Expr::BareWord(_))) => {
            Ok(None)
        }
        // Both markers are transparent to a hash entry: `PositionalPair` says
        // the pair is not a named argument, and the inner `Grouped` says the
        // parens were written (see `paren.rs`). The pair underneath is the entry.
        Expr::PositionalPair(inner) | Expr::Grouped(inner) => hash_pair_from_expr(inner),
        _ => Ok(None),
    }
}

/// One `:name...` entry of a hash literal body: the key and its value, the
/// value wrapped to remember the colonpair form it was written as (`:2b`,
/// `:!b`, `:b(1)`, `:b<x>`, ...), which a `(key, value)` entry cannot say.
// Cost: O(n), n = size of the entry.
fn parse_colon_pair_entry(input: &str) -> PResult<'_, (String, Option<Expr>)> {
    use crate::ast::BinaryForm;
    let (rest, pair) = crate::parser::primary::misc::colonpair::colonpair_expr(input)?;
    if let Expr::Binary {
        left,
        op: crate::token_kind::TokenKind::FatArrow,
        right,
        form,
    } = pair
        && let Expr::Literal(key) = &*left
        && let crate::ast::LitView::Str(key) = key.view()
    {
        let key = key.to_string();
        return Ok(match form {
            BinaryForm::ColonPairTrue => (rest, (key, None)),
            BinaryForm::Infix => (rest, (key, Some(*right))),
            form => (
                rest,
                (
                    key,
                    Some(Expr::spelled(*right, || {
                        crate::ast::spelled::Spelling::ColonPairValue(form)
                    })),
                ),
            ),
        });
    }
    parse_colon_pair_entry_legacy(input)
}

/// The entry parser for a colonpair shape `colonpair_expr` does not build.
/// Parse a colon pair entry inside a hash literal: :name(expr), :name, :!name, :Nname
fn parse_colon_pair_entry_legacy(input: &str) -> PResult<'_, (String, Option<Expr>)> {
    let r = input
        .strip_prefix(':')
        .ok_or_else(|| PError::expected("':'"))?;
    let digit_end = r
        .char_indices()
        .take_while(|(_, c)| crate::ucd::numeric::unicode_decimal_digit_value(*c).is_some())
        .last()
        .map(|(idx, c)| idx + c.len_utf8())
        .unwrap_or(0);
    if digit_end > 0 && r[digit_end..].starts_with('<') {
        return Err(PError::expected("generic radix literal"));
    }

    // :!name
    if let Some(r) = r.strip_prefix('!') {
        let (r, name) = crate::parser::stmt::ident_pub(r)?;
        return Ok((r, (name, Some(Expr::Literal(crate::ast::Literal::FALSE)))));
    }

    // :Nname — numeric colon pair, e.g., :1status means status => 1
    if let Some(first) = r.chars().next()
        && first.is_ascii_digit()
    {
        let digit_end = r.find(|c: char| !c.is_ascii_digit()).unwrap_or(r.len());
        let digits = &r[..digit_end];
        let after_digits = &r[digit_end..];
        if let Ok((r, name)) = crate::parser::stmt::ident_pub(after_digits) {
            let num: i64 = digits.parse().unwrap_or(0);
            return Ok((
                r,
                (name, Some(Expr::Literal(crate::ast::Literal::int(num)))),
            ));
        }
    }

    // :$var / :@var / :%var / :&var (with twigil support)
    if r.starts_with('$') || r.starts_with('@') || r.starts_with('%') || r.starts_with('&') {
        let sigil = &r[..1];
        let after_sigil = &r[1..];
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
        let (r, name) = crate::parser::stmt::ident_pub(after_twigil)?;
        let full_var_name = if twigil.is_empty() {
            name.clone()
        } else {
            format!("{}{}", twigil, name)
        };
        let expr = match sigil {
            "$" => crate::ast::scalar_var_expr(full_var_name),
            "@" => Expr::ArrayVar(full_var_name),
            "%" => Expr::HashVar(full_var_name),
            "&" => Expr::CodeVar(full_var_name),
            _ => unreachable!(),
        };
        return Ok((r, (name, Some(expr))));
    }

    // :name or :name(expr) or :name[items]
    let (r, name) = crate::parser::stmt::ident_pub(r)?;

    // :name(expr) or :name(expr, expr, ...)
    if r.starts_with('(') {
        let (r, _) = parse_char(r, '(')?;
        let (r, _) = ws_inner(r);
        // `:name()` — an EMPTY argument list. There is no expression to parse,
        // so the general path below would fail the whole brace body and the
        // enclosing statement with it (`my @a = { :op<replace>, :path(), ... }`
        // used to be a parse error). The value is the empty list, matching the
        // colonpair parser used outside a hash literal.
        if let Some(after) = r.strip_prefix(')') {
            return Ok((after, (name, Some(Expr::ArrayLiteral(Vec::new())))));
        }
        let (r, first) = expression(r)?;
        let (r, _) = ws_inner(r);
        if r.starts_with(',') {
            let mut items = vec![first];
            let mut r = r;
            while r.starts_with(',') {
                let (r2, _) = parse_char(r, ',')?;
                let (r2, _) = ws_inner(r2);
                // A TRAILING comma (`:path('a',)`) closes the list. Raku reads
                // it as a one-element List, so keep the collected items and
                // stop rather than demanding another expression.
                if r2.starts_with(')') {
                    r = r2;
                    break;
                }
                let (r2, next) = expression(r2)?;
                let (r2, _) = ws_inner(r2);
                items.push(next);
                r = r2;
            }
            let (r, _) = parse_char(r, ')')?;
            return Ok((r, (name, Some(crate::parser::list_or_feed(items)))));
        }
        let (r, _) = parse_char(r, ')')?;
        return Ok((r, (name, Some(first))));
    }

    // :name[items]
    if r.starts_with('[') {
        let (r, _) = parse_char(r, '[')?;
        let (r, _) = ws_inner(r);
        let mut items = Vec::new();
        // `:body[ {...}, ]`: a trailing comma keeps a lone hash as one element
        // instead of flattening it into its pairs, as in the expression-level
        // colonpair (`colonpair.rs`).
        let mut trailing_comma = false;
        let mut r = r;
        while !r.starts_with(']') {
            // Adjacent colonpairs (`:name[:a :b]`) are separate items, not adverbs.
            let (r2, item) = match crate::parser::primary::container::colonpair_run_item(r, ']') {
                Some(parsed) => parsed,
                None => expression(r)?,
            };
            items.push(item);
            let (r2, _) = ws_inner(r2);
            if r2.starts_with(',') {
                let (r2, _) = parse_char(r2, ',')?;
                let (r2, _) = ws_inner(r2);
                r = r2;
                trailing_comma = true;
            } else {
                r = r2;
                trailing_comma = false;
            }
        }
        let (r, _) = parse_char(r, ']')?;
        return Ok((r, (name, Some(Expr::BracketArray(items, trailing_comma)))));
    }

    // :name{...} (block/hash-valued colonpair)
    if r.starts_with('{') {
        let (r, block_or_hash) = block_or_hash_expr(r)?;
        return Ok((r, (name, Some(block_or_hash))));
    }

    // :name<word> or :name<words> (angle bracket form)
    if r.starts_with('<') && !r.starts_with("<<") {
        let (r, _) = parse_char(r, '<')?;
        let end = r
            .find('>')
            .ok_or_else(|| PError::expected("'>' closing angle bracket"))?;
        let content = &r[..end];
        let r = &r[end + 1..];
        let words = split_angle_words(content);
        if words.len() == 1 {
            return Ok((
                r,
                (
                    name,
                    Some(Expr::Literal(crate::parser::angle_word_literal(words[0]))),
                ),
            ));
        }
        let items = words
            .iter()
            .map(|w| Expr::Literal(crate::parser::angle_word_literal(w)))
            .collect();
        return Ok((r, (name, Some(Expr::ArrayLiteral(items)))));
    }

    // :name«words» (French-quote form)
    if r.starts_with('\u{00AB}') {
        let (r, val_expr) = crate::parser::primary::container::french_quote_list(r)?;
        return Ok((r, (name, Some(val_expr))));
    }

    // :name<<words>> (double-angle form)
    if r.starts_with("<<") {
        let (r, val_expr) = crate::parser::primary::container::double_angle_list(r)?;
        return Ok((r, (name, Some(val_expr))));
    }

    // :name (boolean true)
    Ok((r, (name, None)))
}
