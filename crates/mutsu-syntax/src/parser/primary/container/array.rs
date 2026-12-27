use crate::ast::Expr;
use crate::parser::expr::expression;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// Parse an array literal [...].
pub fn array_literal(input: &str) -> PResult<'_, Expr> {
    crate::parser::expr::precedence::brace_goal::with_comma_goal(false, || {
        array_literal_guarded(input)
    })
}

fn array_literal_guarded(input: &str) -> PResult<'_, Expr> {
    // The brackets hold a `semilist`, whose statements are numbered for `use trace`.
    let semilist = input
        .strip_prefix('[')
        .and_then(crate::parser::stmt::trace::semilist_open);
    let result =
        crate::parser::unclosed::bracketed("array composer", input, || array_literal_inner(input));
    match (&result, semilist) {
        (Ok((rest, _)), Some(list)) => list.close_after(rest),
        (Err(_), Some(list)) => list.abandon(),
        _ => {}
    }
    result
}

fn array_literal_inner(input: &str) -> PResult<'_, Expr> {
    let start = input;
    let (input, _) = parse_char(input, '[')?;
    let (input, _) = ws(input)?;
    let mut items = Vec::new();
    if let Ok((input, _)) = parse_char(input, ']') {
        return Ok((input, Expr::BracketArray(items, false)));
    }
    // A top-level `;` sections an array composer just like a parenthesized list:
    // `[1,2;3,4]` is `[(1,2),(3,4)]`. `items` is the current section; completed
    // sections move into `sections`.
    let mut sections: Vec<Vec<Expr>> = Vec::new();
    let mut saw_semicolon = false;
    // An empty semicolon slice contributes `Any` in an array composer.  The
    // first slice can be empty (`[;1]`), and additional semicolons before the
    // first element are additional empty slices (`[;;1]`).
    let (mut rest, first) = if input.starts_with(';') {
        let mut rest = input;
        loop {
            let (r, _) = parse_char(rest, ';')?;
            let (r, _) = ws(r)?;
            saw_semicolon = true;
            sections.push(empty_array_section());
            rest = r;
            if !rest.starts_with(';') {
                break;
            }
        }
        if let Ok((r, _)) = parse_char(rest, ']') {
            return Ok((
                r,
                finalize_array_sections(sections, Vec::new(), saw_semicolon, false),
            ));
        }
        parse_array_statement(rest)?
    } else {
        parse_array_statement(input)?
    };
    items.push(first);
    loop {
        let (r, _) = ws(rest)?;
        if let Some(modified) = modified_section(r, &items) {
            let (r, value) = modified?;
            items = vec![value];
            rest = r;
        } else if let Ok((r, _)) = parse_char(r, ',') {
            let (r, _) = ws(r)?;
            if let Ok((r, _)) = parse_char(r, ']') {
                return Ok((
                    r,
                    finalize_array_sections(sections, items, saw_semicolon, true),
                ));
            }
            // `[1, 2, for LIST]`: the comma ends the list.
            if crate::parser::stmt::modifier::is_stmt_modifier_after_trailing_comma(r) {
                rest = r;
                continue;
            }
            if let Some(after) = r.strip_prefix(',') {
                return Err(PError::fatal_infix_in_term_position(",", after));
            }
            // After a separator we need another element or a closing `]`.
            // Hitting unparseable/end-of-input here means the array composer
            // was never closed (e.g. `[1,`): X::Comp::FailGoal.
            let (r, next) =
                parse_array_element(r).map_err(|error| unclosed_unless_fatal(error, start, r))?;
            items.push(next);
            rest = r;
        } else if r.starts_with(';') {
            // Semicolon section separator.
            let (r, _) = parse_char(r, ';')?;
            let (mut r, _) = ws(r)?;
            saw_semicolon = true;
            sections.push(std::mem::take(&mut items));
            // The first semicolon closes the current section.  Every
            // immediately following semicolon opens an empty section, which
            // is represented by `Any` (`[1;;2]` => `[1, Any, 2]`).
            while r.starts_with(';') {
                let (next, _) = parse_char(r, ';')?;
                let (next, _) = ws(next)?;
                sections.push(empty_array_section());
                r = next;
            }
            if let Ok((r, _)) = parse_char(r, ']') {
                return Ok((
                    r,
                    finalize_array_sections(sections, items, saw_semicolon, false),
                ));
            }
            let (r, next) =
                parse_array_statement(r).map_err(|error| unclosed_unless_fatal(error, start, r))?;
            items.push(next);
            rest = r;
        } else if !r.starts_with(']') && crate::parser::stmt_ending_brace::at_stmt_ending_brace(r) {
            // `{ a => 1 }` at the end of a line ends its statement, so the next
            // line opens a section, as after a `;`.
            saw_semicolon = true;
            sections.push(std::mem::take(&mut items));
            let (r, next) = parse_array_statement(r)?;
            items.push(next);
            rest = r;
        } else {
            let (r, _) = ws(r)?;
            // Space-separated colonpairs form a list without commas, as in a
            // parenthesized list: `[:a :b]`.
            if matches!(
                items.last(),
                Some(Expr::Binary {
                    op: TokenKind::FatArrow,
                    ..
                })
            ) && let Some((r, pair)) = super::colonpair_run_item(r, ']')
            {
                items.push(pair);
                rest = r;
                continue;
            }
            if let Ok((r, _)) = parse_char(r, ']') {
                return Ok((
                    r,
                    finalize_array_sections(sections, items, saw_semicolon, false),
                ));
            }
            // Neither a separator nor the closing bracket: if another term
            // follows, this is "Two terms in a row" (X::Syntax::Confused),
            // e.g. `["a" "b"]`.
            if expression(r).is_ok() {
                return Err(PError::fatal_at(
                    "Confused. Two terms in a row".to_string(),
                    r,
                ));
            }
            if let Some(error) = (!r.starts_with(']'))
                .then(|| crate::parser::broken_list::after_term(r))
                .flatten()
            {
                return Err(error);
            }
            // We have parsed a valid array composer but cannot find the
            // closing `]` (e.g. `[1,2` at end of input): X::Comp::FailGoal.
            let (r, _) = parse_char(r, ']').map_err(|_| array_fail_goal(start, r))?;
            return Ok((
                r,
                finalize_array_sections(sections, items, saw_semicolon, false),
            ));
        }
    }
}

/// Why no element was read at `rest`: the element's own compile error, else that
/// the composer starting at `start` is not closed.
// Cost: O(n), n = length of the source before `rest`.
fn unclosed_unless_fatal(error: PError, start: &str, rest: &str) -> PError {
    crate::parser::broken_list::of_failure(error, rest)
        .unwrap_or_else(|| array_fail_goal(start, rest))
}

/// The value of an empty slice in an array composer (`[;]` is `[Any]`).
fn empty_array_section() -> Vec<Expr> {
    Vec::new()
}

/// The start of one `;` section of an array composer: a pragma statement
/// (`[use Test; 3]`), or its first element.
fn parse_array_statement(input: &str) -> PResult<'_, Expr> {
    match super::semilist_pragma::item(input, ']') {
        Some(item) => Ok(item),
        None => parse_array_element(input),
    }
}

/// Parse one array-composer element.
// Cost: O(n), n = length of the element.
fn parse_array_element(input: &str) -> PResult<'_, Expr> {
    if let Some(item) = super::colonpair_run_item(input, ']') {
        return Ok(item);
    }
    expression(input)
}

/// The section `items` under the statement modifier at `input`, if one stands
/// there (`[ 1, 2 for LIST ]`, `[ 'a' if $x; |@b if $y ]`): it modifies the
/// whole list, as in parentheses.
// Cost: O(n), n = length of the modifier and size of the items.
fn modified_section<'a>(input: &'a str, items: &[Expr]) -> Option<PResult<'a, Expr>> {
    let result = super::meta_ops::try_inline_modifier(input, || {
        crate::rakuast::sections::build_array_section(items.to_vec())
    })?;
    // The modifier parser may decline the keyword (`[1 for 1 { }]`).
    if matches!(&result, Ok((rest, _)) if rest.len() == input.len()) {
        return None;
    }
    Some(result.map(|(rest, modified)| {
        // A statement modifier consumes a trailing `;` (statement terminator) and
        // any following whitespace. Inside an array composer that `;` is a
        // *section separator* the caller's loop must still see, so re-expose it
        // from where it was eaten.
        let consumed = &input[..input.len() - rest.len()];
        match consumed.rfind(';') {
            Some(semi) if consumed[semi + 1..].trim().is_empty() => (&input[semi..], modified),
            _ => (rest, modified),
        }
    }))
}

/// Combine semicolon-separated sections of an array composer. With no semicolon
/// the array is flat. Otherwise each non-empty section becomes one element: a
/// multi-item section is a sub-list, a single-item section is the bare item. A
/// single overall section (e.g. a trailing `;`: `[1,2,3;]`) stays flat.
///
/// The parse keeps the sections as written (`Spelling::ArraySections`);
/// [`crate::rakuast::sections::lower_array_sections`] is the executable shape alone.
// Cost: O(n), n = size of the sections.
pub fn finalize_array_sections(
    mut sections: Vec<Vec<Expr>>,
    current: Vec<Expr>,
    saw_semicolon: bool,
    trailing_comma: bool,
) -> Expr {
    if !saw_semicolon {
        return crate::rakuast::sections::lower_array_sections(
            sections,
            current,
            false,
            trailing_comma,
        );
    }
    if !current.is_empty() {
        sections.push(current);
    }
    let source = sections.clone();
    Expr::spelled(
        crate::rakuast::sections::lower_array_sections(sections, Vec::new(), true, trailing_comma),
        || crate::ast::spelled::Spelling::ArraySections(source),
    )
}

/// Build a fatal `X::Comp::FailGoal` parse error for an unterminated array
/// composer (`[1,2` with no closing `]`).
///
/// A bracket inside it that nothing closes either is the one to report.
/// `start` is the composer's own `[`, `pos` where the search gave up.
fn array_fail_goal(start: &str, pos: &str) -> PError {
    if let Some(inner) = crate::parser::unclosed::error_at(pos) {
        return inner;
    }
    let starter = crate::parser::primary::current_line_number(start);
    fail_goal_error("array composer", "']'", starter, Some(pos))
}

/// Build a fatal `X::Comp::FailGoal` parse error: an opening bracket/quote
/// construct (`dba`) was started but its terminator (`goal`) was never found.
/// `pos` (the parser slice where the terminator search gave up) sets the
/// exception's `.line` to the 1-based line of that position within the original
/// source — matching Rakudo, whose FailGoal `.line` points at where parsing
/// stopped (the EOF line), not the starter. Pass `None` to leave `.line` unset.
pub fn fail_goal_error_at(dba: &str, goal: &str, pos: Option<&str>) -> PError {
    fail_goal_error(dba, goal, 1, pos)
}

/// [`fail_goal_error_at`] for a construct that starts at line `starter`.
// Cost: O(m), m = length of the message.
pub fn fail_goal_error(dba: &str, goal: &str, starter: i64, pos: Option<&str>) -> PError {
    let message = format!(
        "Unable to parse expression in {dba}; couldn't find final {goal} (corresponding starter was at line {starter})"
    );
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "dba",
        crate::ast::compile_error::ErrAttr::str(dba.to_string()),
    );
    attrs.insert(
        "goal",
        crate::ast::compile_error::ErrAttr::str(goal.to_string()),
    );
    if let Some(pos) = pos {
        let line = crate::parser::primary::current_line_number(pos);
        attrs.insert("line", crate::ast::compile_error::ErrAttr::int(line));
    }
    let exception = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Comp::FailGoal"),
        attrs,
    );
    let mut error = PError::fatal_with_exception(message, Box::new(exception));
    error.remaining_len = pos.map(str::len);
    error
}

/// Parse a hash constructor literal: %(key => value, :name, ...)
pub fn percent_hash_literal(input: &str) -> PResult<'_, Expr> {
    if input
        .strip_prefix('%')
        .and_then(super::sigil_context::match_contextualizer)
        .is_some()
    {
        return super::sigil_context::hash_context_paren_expr(input);
    }
    // The parentheses hold a `semilist`, whose statements are numbered for `use trace`.
    let semilist = input
        .strip_prefix("%(")
        .and_then(crate::parser::stmt::trace::semilist_open);
    let parens = input.strip_prefix('%').unwrap_or(input);
    let result =
        crate::parser::unclosed::bracketed(crate::parser::unclosed::CONTEXTUALIZER, parens, || {
            percent_hash_literal_inner(input)
        });
    match (&result, semilist) {
        (Ok((rest, _)), Some(list)) => list.close_after(rest),
        (Err(_), Some(list)) => list.abandon(),
        _ => {}
    }
    result
}

fn percent_hash_literal_inner(input: &str) -> PResult<'_, Expr> {
    let (input, _) = parse_char(input, '%')?;
    let (input, _) = parse_char(input, '(')?;
    let (mut rest, _) = ws(input)?;
    let mut pairs = Vec::new();

    if let Ok((rest_after, _)) = parse_char(rest, ')') {
        return Ok((
            rest_after,
            Expr::Hash(pairs, crate::ast::HashSpelling::Contextualizer),
        ));
    }

    loop {
        let (r, item) = expression(rest)?;
        let (key, value) = match item {
            Expr::Binary {
                left,
                op: TokenKind::FatArrow,
                right,
                form,
            } => {
                let key = match *left {
                    Expr::Literal(lit) => match lit.view() {
                        crate::ast::LitView::Str(s) => s.to_string(),
                        crate::ast::LitView::Int(i) => i.to_string(),
                        _ => return Err(PError::expected("hash pair key")),
                    },
                    _ => return Err(PError::expected("hash pair key")),
                };
                // A bare `:name` keeps no value, as in a `{ :name }` composer
                // (RakuAST spells it `ColonPair::True`). Any other colonpair
                // remembers its written form: the entry is only a (key, value).
                let value = match form {
                    crate::ast::BinaryForm::ColonPairTrue => None,
                    crate::ast::BinaryForm::Infix => Some(*right),
                    form => Some(Expr::spelled(*right, || {
                        crate::ast::spelled::Spelling::ColonPairValue(form)
                    })),
                };
                (key, value)
            }
            _ => return Err(PError::expected("hash pair")),
        };
        pairs.push((key, value));

        let (r, _) = ws(r)?;
        if let Ok((r, _)) = parse_char(r, ',') {
            let (r, _) = ws(r)?;
            if let Ok((r_after, _)) = parse_char(r, ')') {
                return Ok((
                    r_after,
                    Expr::Hash(pairs, crate::ast::HashSpelling::Contextualizer),
                ));
            }
            rest = r;
            continue;
        }
        // Newline-separated colonpairs without commas: treat as separate
        // statements (like Raku), keeping only the last entry.
        if r.starts_with(':') {
            pairs.clear();
            rest = r;
            continue;
        }
        let (r, _) = parse_char(r, ')')?;
        return Ok((
            r,
            Expr::Hash(pairs, crate::ast::HashSpelling::Contextualizer),
        ));
    }
}
