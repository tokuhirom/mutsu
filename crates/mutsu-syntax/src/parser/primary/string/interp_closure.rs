//! A `{ … }` closure interpolated into a double-quoted string.

use super::interp_content::closure_end_in_place;
use super::parse_interpolation_block;
use crate::ast::Expr;
use crate::parser::parse_result::PError;

/// The byte offset of the `}` that closes the closure `rest` starts with, by
/// counting braces.
///
/// Braces inside a quoted string within the block must NOT count: e.g.
/// `"{ $x.subst(/'{' .+? $/, '') }"` carries a literal `{` inside a
/// single-quoted string (here nested in a regex), and `"{ '}' }"` a literal
/// `}`. Skip over `'...'` and `"..."` (honoring `\` escapes) so their braces
/// don't unbalance the scan. `｢...｣` (corner-bracket strings, e.g.
/// `"{ ｢'｣ }"`) nest and never escape, so they need their own counter:
/// otherwise a `'` inside one wrongly starts single-quote tracking and
/// swallows the block's closing `}`.
// Cost: O(n), n = the length of the closure.
fn counted_end(rest: &str) -> Option<usize> {
    let mut depth = 0;
    let mut end = 0;
    let mut in_quote: Option<char> = None;
    let mut escaped = false;
    let mut corner_depth: u32 = 0;
    for (i, c) in rest.char_indices() {
        if corner_depth > 0 {
            match c {
                '｢' => corner_depth += 1,
                '｣' => corner_depth -= 1,
                _ => {}
            }
            continue;
        }
        if let Some(q) = in_quote {
            if escaped {
                escaped = false;
            } else if c == '\\' {
                escaped = true;
            } else if c == q {
                in_quote = None;
            }
            continue;
        }
        match c {
            '｢' => corner_depth = 1,
            '\'' | '"' => in_quote = Some(c),
            // Curly quotes are strings too (`"{ ‘a}’ }"`, #22962).
            '‘' | '‚' => in_quote = Some('’'),
            '“' | '„' => in_quote = Some('”'),
            '{' => depth += 1,
            '}' => {
                depth -= 1;
                if depth == 0 {
                    end = i;
                    break;
                }
            }
            _ => {}
        }
    }
    (end > 0).then_some(end)
}

/// The end of the closure `rest` starts with, as [`counted_end`] gives it
/// unless the text needs the parser to be read.
// Cost: O(n), n = the length of the closure; a trial parse of it when it holds
// a `#` or the count finds no closer.
fn closure_end(rest: &str) -> Option<usize> {
    match counted_end(rest) {
        // The count lost the closer inside what it took for a quoted string
        // (`"{ <'> }"`): parse the closure in place instead.
        None => closure_end_in_place(rest),
        // A brace or a quote inside a comment is text (`"{ #`(}) 1 }"`).
        Some(end) if rest[1..end].contains('#') => closure_end_in_place(rest).or(Some(end)),
        end => end,
    }
}

/// The text between the braces of a closure without the white space around it,
/// except for that of an unspace at the end (`"{ 1 \ }"`).
// Cost: O(w), w = the white space.
fn closure_source(inside: &str) -> &str {
    let source = inside.trim();
    if source.ends_with('\\') {
        inside.trim_start()
    } else {
        source
    }
}

/// The closure `rest` starts with (at its `{`): the text after it, and the
/// block. `None` when nothing closes it.
// Cost: O(n), n = the length of the closure (at most two more parses of it,
// when it does not parse as counted).
pub(super) fn closure(rest: &str) -> Result<Option<(&str, Expr)>, PError> {
    let Some(mut end) = closure_end(rest) else {
        return Ok(None);
    };
    // The body of a heredoc the closure starts follows the line the closure is
    // on (`"{q:to/E/}"`), outside its braces.
    let pulled = crate::parser::stmt::class::token_heredoc::pull_closure_heredocs(
        &rest[1..end],
        &rest[end + 1..],
    );
    if let Some((code, tail)) = pulled
        && let Ok(block) = parse_interpolation_block(Box::leak(code.into_boxed_str()))
    {
        return Ok(Some((tail, block)));
    }
    // DoStmt(Block) for scope isolation: block-local `my` doesn't leak, and a
    // bare `$` is a `state` of THIS block (see `parse_interpolation_block`). An
    // empty `{ }` is still a block (rakudo: `Block`, and `Nil` in string
    // context).
    let mut source = closure_source(&rest[1..end]);
    let mut parsed = parse_interpolation_block(source);
    if parsed.is_err()
        && let Some(close) = closure_end_in_place(rest)
        && close != end
    {
        // The count took a brace of a literal for the closer (`"{ q[}] }"`,
        // `"{ <}> }"`, `"{ $x ~~ /\}/ }"`).
        end = close;
        source = closure_source(&rest[1..end]);
        parsed = parse_interpolation_block(source);
    }
    let block = match parsed {
        Ok(block) => block,
        Err(error) => {
            // The body did not parse as sliced at the brace that matched by
            // count. rakudo parses the closure in place, so its first error is
            // the one the unsliced text gives (`"a { inside string" }"`: "Two
            // terms in a row" at the quote, #19957). Report that one when it is
            // fatal.
            if let Err(in_place) = crate::parser::stmt::stmt_list_pub(&rest[1..])
                && in_place.is_fatal()
            {
                return Err(in_place);
            }
            return Err(error.within(rest, source));
        }
    };
    let after = &rest[end + 1..];
    crate::parser::decl_doc::attach_block(rest, after);
    // Where the block is written: the statement its terms belong to in the
    // RakuAST view.
    crate::parser::term_origins::note(&block, crate::parser::primary::source_span(rest, after));
    Ok(Some((after, block)))
}
