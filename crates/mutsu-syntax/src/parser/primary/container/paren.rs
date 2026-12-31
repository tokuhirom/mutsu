use crate::ast::Expr;
use crate::parser::expr::{expression, expression_no_sequence, expression_no_word_logical};
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// `X::Syntax::Adverb`: a colonpair immediately follows a term that cannot
/// take one. `spelled` is the term's own source text and appears in both the
/// message and the `.what` attribute.
pub(in crate::parser) fn adverb_not_allowed_error(spelled: &str) -> PError {
    let message = format!("You can't adverb {spelled}");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "what",
        crate::ast::compile_error::ErrAttr::str(spelled.to_string()),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Adverb"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(exception))
}

/// Refuse an adverb behind `term`, which takes none (`::?CLASS:D`); `rest`
/// follows the term. The error is reported behind the adverb.
// Cost: O(n), n = length of the adverb.
pub(in crate::parser) fn refuse_adverb_of_term(term: &str, rest: &str) -> Result<(), PError> {
    let Ok((after, _)) = ws(rest) else {
        return Ok(());
    };
    if rest[..rest.len() - after.len()].contains('\n') || !looks_like_colonpair_start(after) {
        return Ok(());
    }
    let Ok((end, _)) = crate::parser::primary::misc::colonpair_expr(after) else {
        return Ok(());
    };
    let mut error = adverb_not_allowed_error(term);
    error.remaining_len = Some(end.len());
    Err(error)
}

use super::meta_ops::{starts_with_sequence_op, try_inline_modifier, try_parse_sequence_in_paren};
use crate::rakuast::list_infix::{
    finalize_paren_list, maybe_curry_xz_metaop, normalize_chained_zip_meta,
    normalize_sequence_waypoints,
};
use crate::rakuast::sections::lower_paren_sections;

/// Parse a parenthesized expression or list.
pub fn paren_expr(input: &str) -> PResult<'_, Expr> {
    // The parentheses hold a `semilist`, whose statements are numbered for `use trace`.
    let semilist = input
        .strip_prefix('(')
        .and_then(crate::parser::stmt::trace::semilist_open);
    // Parens open a fresh nesting context: nothing inside binds to a prefix
    // operator waiting outside the group.
    let result = crate::parser::unclosed::bracketed("parenthesized expression", input, || {
        crate::parser::expr::without_pending_prefix(|| paren_expr_inner(input))
    });
    match (&result, semilist) {
        (Ok((rest, _)), Some(list)) => list.close_after(rest),
        (Err(_), Some(list)) => list.abandon(),
        _ => {}
    }
    let (rest, expr) = result?;
    Ok((rest, mark_parenthesized(expr)))
}

/// Record that the source wrote parentheses around `expr`.
///
/// The parser used to add this marker only for a narrow allowlist of shapes,
/// each entry buying one specific downstream behaviour, which left the AST
/// unable to say what raku says: rakudo models any `(...)` as
/// `Circumfix::Parentheses(SemiList(...))`. The marker is now unconditional, so
/// a parenthesization is a property of the *source*, not of who happens to care
/// about it. `Grouped` stays transparent to the compiler; the consumers that
/// read it read the same thing they always did, just in more places.
///
/// Two shapes place the marker differently:
///
/// - `PositionalPair` keeps the marker on the *inside*. Every call-argument path
///   keys on `PositionalPair` being outermost to tell `f((a => 1))` (a
///   positional `Pair`) from `f(a => 1)` (a named argument).
/// - An already-`Grouped` expression is wrapped again, because a second pair of
///   parentheses is a second `Circumfix::Parentheses` in rakudo — and, for
///   Whatever-currying, the layer that freezes the curry. `(*)` is a curry point
///   and `((*))` is a literal `Whatever` value; `(*.flip)` composes into an
///   enclosing curry while `((*.flip))` is a finished `WhateverCode` you can
///   call `.assuming` on. `parser::expr::is_frozen_whatever` reads that layer
///   count back, which is why the freeze needs no source-text rescan.
fn mark_parenthesized(expr: Expr) -> Expr {
    match expr {
        Expr::PositionalPair(inner) => {
            Expr::PositionalPair(Box::new(Expr::Grouped(Box::new(*inner))))
        }
        other => Expr::Grouped(Box::new(other)),
    }
}

/// The rest of a parenthesized semilist after `modified`, a statement carrying
/// a modifier. It is the value of the parentheses when it is the only
/// statement, with or without its own `;` (`(|(1, 2) if $x;)`), and one of
/// their sections otherwise (`(1; 2 if $x; 3)`).
fn after_modified_statement(
    input: &str,
    sections: Vec<Vec<Expr>>,
    modified: Expr,
    saw_semicolon: bool,
) -> PResult<'_, Expr> {
    let (input, _) = ws(input)?;
    if !saw_semicolon {
        let after = match input.strip_prefix(';') {
            Some(after) => ws(after)?.0,
            None => input,
        };
        if let Some(rest) = after.strip_prefix(')') {
            return Ok((rest, modified));
        }
    }
    if !input.starts_with([';', ')']) {
        return Err(PError::expected("';' or ')' after a modified statement"));
    }
    paren_sections_tail(input, sections, vec![modified], saw_semicolon)
}

fn paren_expr_inner(input: &str) -> PResult<'_, Expr> {
    // Try the comprehensive parenthesized assignment parser first.
    // This handles complex LHS forms like %hash{...}, @arr[...], method calls, etc.
    if let Ok((rest, assign_expr)) = crate::parser::stmt::assign::try_parse_assign_expr(input) {
        // `mark_parenthesized` adds the `Grouped` marker on the way out.
        return Ok((rest, assign_expr));
    }
    let (input, _) = parse_char(input, '(')?;
    let (input, _) = ws(input)?;
    crate::parser::stmt::check_statement_lead(input)?;
    let content_start = input;
    if let Ok((input, _)) = parse_char(input, ')') {
        return Ok((input, Expr::ArrayLiteral(Vec::new())));
    }
    // `(;)`, `(;1)`: the semilist opens with empty statements.
    if input.starts_with(';') {
        let mut sections = Vec::new();
        let input = take_empty_statements(input, &mut sections)?;
        if let Ok((input, _)) = parse_char(input, ')') {
            return Ok((input, finalize_paren_sections(sections, Vec::new(), true)));
        }
        let (input, first) = match super::semilist_pragma::item(input, ')') {
            Some(item) => item,
            None => expression_no_sequence(input)?,
        };
        return paren_sections_tail(input, sections, vec![first], true);
    }
    // `(use Test; 3)`.
    if let Some((input, first)) = super::semilist_pragma::item(input, ')') {
        return match input.strip_prefix(')') {
            Some(rest) => Ok((rest, first)),
            None => paren_sections_tail(input, Vec::new(), vec![first], false),
        };
    }
    // Try class declaration in parens: (class A { })
    if (input.starts_with("class ") || input.starts_with("class\t") || input.starts_with("class\n"))
        && let Ok((r, class_stmt)) = crate::parser::stmt::class::class_decl(input)
    {
        let (r, _) = ws(r)?;
        if let Ok((r, _)) = parse_char(r, ')') {
            return Ok((r, Expr::DoStmt(Box::new(class_stmt))));
        }
    }
    // Try temp/let statement in parens: (temp @a), (temp $x = 42), (let $x = 42)
    // Guard: only try if input starts with the keyword followed by whitespace or sigil.
    if (input.starts_with("temp ") || input.starts_with("temp\t") || input.starts_with("temp\n"))
        && let Ok((r, stmt)) = crate::parser::stmt::temp_stmt_pub(input)
    {
        let (r, _) = ws(r)?;
        if let Ok((r, _)) = parse_char(r, ')') {
            return Ok((r, Expr::DoStmt(Box::new(stmt))));
        }
    }
    if (input.starts_with("let ") || input.starts_with("let\t") || input.starts_with("let\n"))
        && let Ok((r, stmt)) = crate::parser::stmt::let_stmt_pub(input)
    {
        let (r, _) = ws(r)?;
        if let Ok((r, _)) = parse_char(r, ')') {
            return Ok((r, Expr::DoStmt(Box::new(stmt))));
        }
    }
    // Try assignment expression: ($var = expr), (@arr = expr), (%hash = expr), or compound forms.
    // Its value stops at a loose word-logical: `($x = 0 or 5)` is `($x = 0) or 5`.
    let (input, first) = if let Ok((r, var_expr)) = expression_no_sequence(input) {
        let (r2, _) = ws(r)?;
        let assign_target = match &var_expr {
            Expr::Var(name) => Some((name.clone(), Expr::Var(name.clone()))),
            Expr::ArrayVar(name) => Some((format!("@{}", name), Expr::ArrayVar(name.clone()))),
            Expr::HashVar(name) => Some((format!("%{}", name), Expr::HashVar(name.clone()))),
            // A bareword target is a term, spelled by its term key (ADR-12441).
            Expr::BareWord(name) => Some((
                crate::term_names::bareword_target_key(name),
                Expr::BareWord(name.clone()),
            )),
            _ => None,
        };
        if let Some((assign_name, lhs_expr)) = assign_target {
            if r2.starts_with('=') && !r2.starts_with("==") && !r2.starts_with("=>") {
                // Simple assignment: ($var = expr)
                let r2 = &r2[1..];
                let (r2, _) = ws(r2)?;
                let (r2, rhs) = expression_no_word_logical(r2)?;
                (
                    r2,
                    Expr::AssignExpr {
                        name: assign_name,
                        expr: Box::new(rhs),
                        is_bind: false,
                    },
                )
            } else if let Some(stripped) = r2.strip_prefix("::=").or_else(|| r2.strip_prefix(":="))
            {
                // Binding expression in parens: ($var := expr)
                let (r2, _) = ws(stripped)?;
                let (r2, rhs) = expression_no_word_logical(r2)?;
                (
                    r2,
                    Expr::AssignExpr {
                        name: assign_name,
                        expr: Box::new(rhs),
                        is_bind: true,
                    },
                )
            } else if let Some((stripped, op)) =
                crate::parser::stmt::assign::parse_compound_assign_op(r2)
            {
                // Compound assignment: ($var += expr)
                let (r2, _) = ws(stripped)?;
                let (r2, rhs) = expression_no_word_logical(r2)?;
                (
                    r2,
                    Expr::AssignExpr {
                        name: assign_name,
                        expr: Box::new(Expr::Binary {
                            left: Box::new(lhs_expr),
                            op: op.token_kind(),
                            right: Box::new(rhs),
                            form: Default::default(),
                        }),
                        is_bind: false,
                    },
                )
            } else {
                (r, var_expr)
            }
        } else {
            // Non-variable LHS compound assignment (e.g. `(* *= 2)` for WhateverCode)
            if let Some((stripped, op)) = crate::parser::stmt::assign::parse_compound_assign_op(r2)
            {
                let (r2, _) = ws(stripped)?;
                let (r2, rhs) = expression_no_word_logical(r2)?;
                (
                    r2,
                    Expr::Binary {
                        left: Box::new(var_expr),
                        op: op.token_kind(),
                        right: Box::new(rhs),
                        form: Default::default(),
                    },
                )
            } else {
                (r, var_expr)
            }
        }
    } else {
        expression_no_sequence(input)?
    };
    let (input, first) =
        crate::parser::stmt::word_logical_split::wrap_trailing_word_logical_expr(input, first)?;
    // Kept un-skipped: the list loop below looks for a line break in the gap.
    let after_first = input;
    let (input, _) = ws(input)?;
    // A colonpair directly following a bare literal is illegal -- rakudo lets an
    // adverb attach to a call (`foo :bar`, absorbed as a named arg) or even a
    // binary-operator call (`1+2 :foo` -> `infix:<+>(1, 2, :foo)`), but not to a
    // plain literal term (`(3 :foo)`, `("str" :foo)`). Diagnosed with the term's
    // own source text, matching rakudo's exact wording (verified against
    // `raku -e '(3 :foo)'`: "You can't adverb 3").
    if matches!(&first, Expr::Literal(_) | Expr::LiteralSrc(_, _))
        && looks_like_colonpair_start(input)
    {
        let spelled = content_start[..content_start.len() - input.len()].trim_end();
        return Err(adverb_not_allowed_error(spelled));
    }
    // If sequence syntax appears, try full expression parsing first.
    // This avoids mis-parsing cases like ("a"...* ~~ / z /) where
    // sequence is followed by another infix operator.
    super::meta_ops::refuse_list_infix_seed(content_start, &first, input)?;
    if starts_with_sequence_op(input)
        && let Ok((r_full, full_expr)) = expression(content_start)
    {
        let (r_full_ws, _) = ws(r_full)?;
        if let Ok((r_after, _)) = parse_char(r_full_ws, ')') {
            return Ok((
                r_after,
                normalize_chained_zip_meta(normalize_sequence_waypoints(full_expr)),
            ));
        }
        // When content starts with nested parens, the full parse can already
        // consume the closing ')' of this paren expression (e.g. `(() ... *)`).
        if content_start.starts_with('(') && r_full_ws.is_empty() {
            return Ok((
                r_full_ws,
                normalize_chained_zip_meta(normalize_sequence_waypoints(full_expr)),
            ));
        }
    }
    // Check for inline statement modifier: ($_ with data), (expr if cond), etc.
    if let Some(result) = try_inline_modifier(input, || first.clone()) {
        let (rest, modified) = result?;
        return after_modified_statement(rest, Vec::new(), modified, false);
    }
    // Check for sequence operator after single item: (1 ... 5)
    if let Some(seq) = try_parse_sequence_in_paren(input, std::slice::from_ref(&first)) {
        return seq;
    }
    if let Ok((input, _)) = parse_char(input, ')') {
        // Parenthesized pair: (:a(3)) — mark as positional so it's not treated
        // as a named argument in function calls. The `Grouped` marker that
        // records the parentheses is added by `mark_parenthesized` on the way
        // out, *inside* this wrapper: the `PositionalPair` marker every
        // call-argument path keys on must stay outermost.
        let first = if matches!(
            &first,
            Expr::Binary {
                op: TokenKind::FatArrow,
                ..
            }
        ) {
            Expr::PositionalPair(Box::new(first))
        } else {
            first
        };
        // Curry BEFORE normalizing chained Z meta-ops: `1 Z+ * Z+ 3` must become
        // a WhateverCode wrapping the nested meta-op, not a (non-curryable) `zip`
        // call. A non-currying meta-op still normalizes as before.
        let result = match maybe_curry_xz_metaop(first) {
            // ADR-0033 Phase 1: a curried result is now a `WhateverCurry`
            // marker rather than a built `Lambda`/`AnonSubParams` closure;
            // keep it out of `normalize_chained_zip_meta` just the same.
            curried @ (Expr::WhateverCurry(..)
            | Expr::Lambda { .. }
            | Expr::AnonSubParams { .. }) => curried,
            other => normalize_chained_zip_meta(other),
        };
        // Every one of the behaviours that used to be bought here by a narrow
        // allowlist — the junction chain-flattener boundary, the listop-closing
        // `(done)`, the isolated feed, `($a) = 1,2,3` as a list assignment, the
        // tight parenthesized assignment, and the X/Z meta-op argument boundary
        // — is now bought by the *unconditional* marker `mark_parenthesized`
        // adds on the way out. The parentheses are recorded because the source
        // wrote them, not because one downstream consumer asked for them.
        //
        return Ok((input, result));
    }
    // Comma-separated list with sequence operator detection
    // Use expression_no_sequence so that `...` is not consumed as part of an item
    //
    // A top-level `;` inside `(...)` separates the list into "sections", one per
    // semicolon-group: `(1,2;3,4)` is `((1,2),(3,4))`, not the flat `(1,2,3,4)`.
    // `items` accumulates the CURRENT section; completed sections move into
    // `sections`. With no semicolon present, the result is the usual flat list.
    paren_sections_tail(after_first, Vec::new(), vec![first], false)
}

/// Each `;` at `input` (after the one already taken) ends an empty statement:
/// push one empty section per `;`.
fn take_empty_statements<'a>(
    mut input: &'a str,
    sections: &mut Vec<Vec<Expr>>,
) -> Result<&'a str, PError> {
    while let Some(after) = input.strip_prefix(';') {
        sections.push(Vec::new());
        input = ws(after)?.0;
    }
    Ok(input)
}

/// The rest of a parenthesized comma / semicolon list after its first item.
fn paren_sections_tail(
    input_rest: &str,
    mut sections: Vec<Vec<Expr>>,
    mut items: Vec<Expr>,
    mut saw_semicolon: bool,
) -> PResult<'_, Expr> {
    let mut input_rest = input_rest;
    let mut folded = (0, crate::ast::left_sigil::LeftSigil::Unset);
    loop {
        let (input, _) = ws(input_rest)?;
        // Space-separated colonpairs form a list without commas: (:$a :$b),
        // (:a(1) :b(2) :c(3)). A colonpair immediately followed by another
        // colonpair (no separating comma) continues the current list.
        if items.last().is_some_and(is_colonpair_expr) && looks_like_colonpair_start(input) {
            let (r, pair) = crate::parser::primary::misc::colonpair_expr(input)?;
            items.push(pair);
            input_rest = r;
            continue;
        }
        if let Ok((input, _)) = parse_char(input, ')') {
            return Ok((
                input,
                finalize_paren_sections(sections, items, saw_semicolon),
            ));
        }
        // Check for sequence operator before comma (not inside a semicolon list)
        if !saw_semicolon && let Some(seq) = try_parse_sequence_in_paren(input, &items) {
            return seq;
        }
        // A statement modifier terminating the list: `(1, 2 if True, 3)`. The
        // content of `(...)` is a semilist of *statements*, so the whole
        // comma expression parsed so far is the modified statement and the
        // modifier's condition is itself a full comma expression — hence
        // `(1, 2 if True, 3)` is `(1, 2)` and `(1, 2 unless False, 3)` is
        // `Empty` (the condition `(False, 3)` is a truthy 2-element list).
        // The single-item spelling is handled before the loop; this is the
        // multi-item one, which used to die with "',' or ';' in parenthesized
        // list".
        // An item without a comma (`(0; $_ for 1..3)`) is no list.
        if !items.is_empty()
            && let Some(result) = try_inline_modifier(input, || match items.as_slice() {
                [item] => item.clone(),
                _ => finalize_paren_list(items.clone()),
            })
        {
            let (rest, modified) = result?;
            return after_modified_statement(rest, sections, modified, saw_semicolon);
        }
        // `(1; 1 ... 5)`: the sequence operator owns the comma level of its own
        // statement only.
        if saw_semicolon && starts_with_sequence_op(input) {
            let (rest, sequence) = super::meta_ops::build_sequence_from_seeds(
                input,
                std::mem::take(&mut items),
                super::meta_ops::Operands::Whole,
            )?;
            let (rest, sequence) = crate::parser::expr::feed_tail(rest, sequence)?;
            items.push(sequence);
            folded = (0, crate::ast::left_sigil::LeftSigil::Unset);
            input_rest = rest;
            continue;
        }
        let sep = if input.starts_with(',') {
            ','
        } else if input.starts_with(';') {
            ';'
        } else if crate::parser::stmt_ending_brace::at_stmt_ending_brace(input) {
            // `({ 1 }` and `.b)` on the next line: the `}` ended a statement.
            saw_semicolon = true;
            sections.push(std::mem::take(&mut items));
            folded = (0, crate::ast::left_sigil::LeftSigil::Unset);
            let (r, next) = expression_no_sequence(input)?;
            items.push(next);
            input_rest = r;
            continue;
        } else {
            // The next line opens with a plain term after an item that ended the
            // previous line: a missing `,` or `;` (rakudo: "Two terms in a row
            // across lines", the same diagnosis the statement list gives).
            if input_rest[..input_rest.len() - input.len()].contains(['\n', '\r'])
                && crate::parser::stmt::next_line_opens_with_plain_term(input)
            {
                return Err(PError::fatal_at(
                    "X::Syntax::Confused: Two terms in a row across lines (missing semicolon or comma?)"
                        .to_string(),
                    input_rest,
                ));
            }
            return Err(PError::expected_at(
                "',' or ';' in parenthesized list",
                input,
            ));
        };
        let (input, _) = parse_char(input, sep)?;
        let (input, _) = ws(input)?;
        let mut input = input;
        if sep == ';' {
            saw_semicolon = true;
            sections.push(std::mem::take(&mut items));
            // `(1;;2)`: each further `;` ends an empty statement, a `Nil` section.
            input = take_empty_statements(input, &mut sections)?;
        }
        if !items.is_empty()
            && let Some(result) = try_inline_modifier(input, || finalize_paren_list(items.clone()))
        {
            let (rest, modified) = result?;
            return after_modified_statement(rest, sections, modified, saw_semicolon);
        }
        if let Ok((input, _)) = parse_char(input, ')') {
            crate::parser::expr::precedence::end_with_comma(&mut items);
            return Ok((
                input,
                finalize_paren_sections(sections, items, saw_semicolon),
            ));
        }
        if sep == ';'
            && let Some((input, pragma)) = super::semilist_pragma::item(input, ')')
        {
            items.push(pragma);
            input_rest = input;
            continue;
        }
        // The sigil the items of this section leave, folding in only the items
        // added since the last element.
        let (seen, sigil) = match folded {
            (seen, sigil) if sep == ',' => (seen, sigil),
            _ => (0, crate::ast::left_sigil::LeftSigil::Unset),
        };
        let sigil = items[seen..]
            .iter()
            .fold(sigil, crate::ast::left_sigil::after);
        folded = (items.len(), sigil);
        let (input, next) =
            crate::ast::left_sigil::inherit(input, sigil, || expression_no_sequence(input))?;
        items.push(next);
        input_rest = input;
    }
}

/// Combine semicolon-separated sections of a parenthesized list. With no
/// semicolon seen the list is flat (`finalize_paren_list`). Otherwise each
/// non-empty section becomes one element: a multi-item section is a sub-list,
/// a single-item section is the bare item. A single overall section (e.g. a
/// trailing `;`: `(1,2,3;)`) is NOT wrapped, matching Raku.
///
/// The parse keeps the sections as written (`Spelling::ParenSections`);
/// [`crate::rakuast::sections::lower_paren_sections`] is the executable shape alone.
// Cost: O(n), n = size of the sections.
pub fn finalize_paren_sections(
    mut sections: Vec<Vec<Expr>>,
    current: Vec<Expr>,
    saw_semicolon: bool,
) -> Expr {
    if !saw_semicolon {
        return finalize_paren_list(current);
    }
    if !current.is_empty() {
        sections.push(current);
    }
    let source = sections.clone();
    Expr::spelled(lower_paren_sections(sections, Vec::new(), true), || {
        crate::ast::spelled::Spelling::ParenSections(source)
    })
}

/// Check if an expression is a colonpair (represented as a FatArrow binary expression).
fn is_colonpair_expr(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Binary {
            op: TokenKind::FatArrow,
            ..
        }
    )
}

/// Check if the input starts with a colonpair pattern (`:name`, `:!name`, `:name(...)`, etc.)
/// but not `::` (namespace separator) or `:=` (binding) or `:N<radix>` (radix literal).
/// A colonpair list item that ends at an item boundary (`,`, `;`, `closer`)
/// or in front of another colonpair: `f(:a :b)` and `[:a :b]` hold both.
/// `expression` would take the second pair as an adverb on the first (rakudo's
/// rule for a colonpair *term*, `my @a = :a :b` is `[:a]`), so a list parser
/// reads such an item here first.
pub(in crate::parser) fn colonpair_run_item(input: &str, closer: char) -> Option<(&str, Expr)> {
    if !looks_like_colonpair_start(input) {
        return None;
    }
    let (rest, pair) = crate::parser::primary::misc::colonpair_expr(input).ok()?;
    let after = rest.trim_start();
    if !(after.is_empty()
        || after.starts_with([',', ';', closer])
        || looks_like_colonpair_start(after))
    {
        return None;
    }
    // This path bypasses `primary`, which notes a term's range.
    crate::parser::primary::note_origin(input, rest, &pair);
    Some((rest, pair))
}

pub(in crate::parser) fn looks_like_colonpair_start(input: &str) -> bool {
    let Some(r) = input.strip_prefix(':') else {
        return false;
    };
    if r.starts_with(':') || r.starts_with('=') {
        return false;
    }
    // :36<...> is a radix literal, not a colonpair
    let digit_end = r
        .char_indices()
        .take_while(|(_, c)| crate::ucd::numeric::unicode_decimal_digit_value(*c).is_some())
        .last()
        .map(|(idx, c)| idx + c.len_utf8())
        .unwrap_or(0);
    if digit_end > 0 && r[digit_end..].starts_with('<') {
        return false;
    }
    // `:42c` — a numeric value in front of the key.
    if digit_end > 0 {
        return r[digit_end..].starts_with(|c: char| c.is_alphabetic() || c == '_');
    }
    // Must start with an identifier char, `!` (negated colonpair), or a sigil
    // (`:$var`/`:@var`/`:%var`/`:&var` shorthand colonpair).
    r.starts_with(|c: char| {
        c.is_alphabetic() || c == '_' || c == '!' || c == '$' || c == '@' || c == '%' || c == '&'
    })
}
