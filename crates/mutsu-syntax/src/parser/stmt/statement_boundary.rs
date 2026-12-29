use super::*;

/// Check if a statement ends with a block (closing `}`).
/// These "statement-ending blocks" can omit the semicolon only if followed
/// by a newline, semicolon, closing brace, comma, or end-of-input.
pub(super) fn is_block_ending_stmt(stmt: &Stmt, consumed: &str) -> bool {
    match stmt {
        // A genuinely empty body is still a block. The consumed source can
        // establish that fact where an empty statement vector cannot.
        Stmt::SubDecl { body, .. } => !body.is_empty() || consumed.ends_with('}'),
        // `when`/`default` block statements take a `{...}` body and, unlike
        // `if`/`for`/etc., are not followed by any same-line continuation
        // keyword (no `else`/`elsif`) and do not consume trailing statement
        // modifiers. So `when 1 { } when 2 { }` on one line (no `;`) is a
        // "Strange text after block" error in Raku, matching `given $x { ... }`.
        Stmt::When { .. } | Stmt::Default(_) => true,
        // The same, kept in its RakuAST shape by a `.AST` parse.
        Stmt::Ast(node) => matches!(
            node.as_ref(),
            crate::ast::parsed::ParsedStmt::When { .. }
                | crate::ast::parsed::ParsedStmt::Default(_)
        ),
        // A direct method declaration ends with its body. Lexical and
        // package-qualified methods are excluded because `my_decl` parses their
        // trailing statement modifier before returning them here. The `is_my`
        // flag also marks direct submethods, which the declaration parser handles
        // without `my_decl`.
        Stmt::MethodDecl {
            is_my: false,
            is_our: false,
            ..
        }
        | Stmt::MethodDecl {
            is_submethod: true,
            is_our: false,
            ..
        } => true,
        // A `token`/`rule`/`regex` declaration ends with its body too
        // (`token a { x } token b { y }` on one line is the same error as two
        // `sub`s, #19030). `my`/`our` ones go through `my_decl`, as methods do.
        Stmt::TokenDecl {
            is_my: false,
            is_our: false,
            ..
        }
        | Stmt::RuleDecl {
            is_my: false,
            is_our: false,
            ..
        } => true,
        // Stmt::Block, Stmt::If, Stmt::For, ClassDecl, RoleDecl, Package, etc. are
        // also excluded for similar reasons -- they may go through paths that consume
        // trailing separators before returning to stmt_list_with_mode.
        _ => false,
    }
}

/// Check a proto body's source boundary before its AST loses body syntax.
pub(super) fn require_proto_body_boundary(rest: &str) -> Result<(), PError> {
    if has_statement_separator(rest) || rest.starts_with(['(', '[', '{', '<', ')', ']']) {
        return Ok(());
    }
    let (next, _) = ws(rest)?;
    if next.starts_with('.') || super::modifier::is_stmt_modifier_keyword(next) {
        return Ok(());
    }
    Err(missing_block_separator(rest))
}

/// The error for text after a block's `}`; `rest` starts just after the brace.
pub(in crate::parser) fn missing_block_separator(rest: &str) -> PError {
    PError::fatal_at(
        "X::Syntax::Confused: Strange text after block (missing semicolon or comma?)".to_string(),
        rest,
    )
}

/// A closing brace on an index ends a term. Give its unfinished operators
/// the same diagnosis as after a variable, before blaming a block separator.
pub(super) fn text_after_brace(stmt: &Stmt, source: &str, at: usize) -> PError {
    let last = match stmt {
        Stmt::Expr(expr) => Some(expr),
        Stmt::Say(args) | Stmt::Put(args) | Stmt::Print(args) | Stmt::Note(args) => args.last(),
        Stmt::Call { args, .. } => match args.last() {
            Some(crate::ast::CallArg::Positional(expr)) => Some(expr),
            _ => None,
        },
        _ => None,
    };
    if matches!(last, Some(crate::ast::Expr::Index { .. }))
        && let Some(error) = crate::parser::dangling_prefix::error_at(source, at)
    {
        return error;
    }
    text_after_block(&source[at..])
}

/// The error for `rest`, the text after the block that ends a statement: a
/// `:=` there has the block as its left side, which names no container.
// Cost: O(w), w = white space ahead of the text.
pub(super) fn text_after_block(rest: &str) -> PError {
    let next = ws(rest).map_or(rest, |(next, _)| next);
    if next.starts_with(":=") || next.starts_with("::=") {
        return PError::no_bind_target(rest);
    }
    missing_block_separator(rest)
}

/// `consumed`, the text of a statement, without the comments and Pod after it.
// Cost: O(1) amortized.
pub(in crate::parser) fn without_trailing_pod(consumed: &str) -> &str {
    let end = consumed.as_ptr() as usize + consumed.len();
    crate::parser::primary::trivia_runs::start_of_run_ending_at(end)
        .and_then(|start| start.checked_sub(consumed.as_ptr() as usize))
        .and_then(|length| consumed.get(..length))
        .unwrap_or(consumed)
}

/// Whether the statement `consumed` lacks the `;` or `}` that ends it while
/// `next`, the text after the line break behind it, goes on.
///
/// `consumed` may end in a comment or a heredoc's body that the statement parser
/// took along with the `;`: such a statement is judged only when no `;` or `}`
/// can stand before that text. A stray `\` is no term: reading it as the next
/// statement reports the plain "Confused".
// Cost: O(|consumed|) for a statement with no visible end, O(1) otherwise.
pub(super) fn runs_into_next_line(consumed: &str, next: &str) -> bool {
    if consumed.is_empty()
        || consumed.ends_with([';', '}'])
        || next.is_empty()
        || next.starts_with([';', '}', ')', ']', ',', '\\'])
    {
        return false;
    }
    // `use v6` may end with its line. A bare `next` takes what follows as its
    // arguments, which mutsu runs as the next statement: no code is reached.
    const PRAGMAS: [&str; 3] = ["use", "no", "need"];
    const CONTROLS: [&str; 5] = ["next", "last", "redo", "proceed", "succeed"];
    if PRAGMAS
        .iter()
        .any(|word| super::keyword(word, consumed).is_some())
        || CONTROLS.contains(&consumed)
    {
        return false;
    }
    let ended_before_comment = consumed
        .match_indices('#')
        .any(|(at, _)| consumed[..at].trim_end().ends_with([';', '}']));
    let has_heredoc = [":to", ":heredoc", "qto", "Qto"]
        .iter()
        .any(|adverb| consumed.contains(adverb));
    !ended_before_comment && !has_heredoc
}

/// The error for a comma after the statement `consumed`, which `rest` follows,
/// when the statement is no term a list could go on from: a control statement
/// ending in its block, or an `also` one.
// Cost: O(1).
pub(super) fn comma_after_statement(consumed: &str, rest: &str) -> Option<PError> {
    const CONTROL: [&str; 15] = [
        "if", "unless", "with", "without", "while", "until", "for", "loop", "repeat", "given",
        "when", "default", "whenever", "CATCH", "CONTROL",
    ];
    let starts_with = |word: &&str| super::keyword(word, consumed).is_some();
    if starts_with(&"also") {
        return Some(PError::fatal_at(
            "X::Syntax::Confused: Confused".to_string(),
            rest,
        ));
    }
    (consumed.ends_with('}') && CONTROL.iter().any(starts_with))
        .then(|| missing_block_separator(rest))
}

/// A `sub` declaration statement that an infix or a method call continues on
/// the same line (`sub f { } + 1`, `sub f { }.name`) is an expression whose
/// term is the `Sub`, as rakudo parses it (#22962). The statement re-parses as
/// that expression; any other statement is kept.
pub(super) fn routine_expression_continuation<'a>(
    input: &'a str,
    rest: &'a str,
    stmt: Stmt,
) -> PResult<'a, Stmt> {
    if !matches!(stmt, Stmt::SubDecl { .. } | Stmt::Phaser { .. }) || has_statement_separator(rest)
    {
        return Ok((rest, stmt));
    }
    let next = rest.trim_start_matches([' ', '\t']);
    if next.starts_with(['{', '(', '[']) || super::modifier::is_stmt_modifier_keyword(next) {
        return Ok((rest, stmt));
    }
    // The expression has to read past the whitespace and comments after the
    // block, or nothing continues it (`sub f {} sub g {2}`).
    let (next, _) = super::ws(rest)?;
    match super::simple::expr_stmt(input) {
        Ok((expr_rest, expr_stmt)) if expr_rest.len() < next.len() => Ok((expr_rest, expr_stmt)),
        _ => Ok((rest, stmt)),
    }
}

/// A routine declaration can continue with a postfix or statement modifier.
/// `rest` follows the declaration and `next` the space after it: a subscript
/// (`proto f(|) {*}[0]`) has to touch the block.
// Cost: O(1).
pub(super) fn routine_decl_continuation_follows(stmt: &Stmt, rest: &str, next: &str) -> bool {
    matches!(
        stmt,
        Stmt::SubDecl { .. }
            | Stmt::ProtoDecl { .. }
            | Stmt::ProtoToken { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::MethodDecl {
                is_my: false,
                is_our: false,
                ..
            }
            | Stmt::MethodDecl {
                is_submethod: true,
                is_our: false,
                ..
            }
    ) && (next.starts_with('.')
        || rest.starts_with(['[', '(', '{', '<'])
        || super::modifier::is_stmt_modifier_keyword(next))
}

/// The characters that end a line, and with it a statement after a block.
pub(in crate::parser) const LINE_ENDS: [char; 7] = [
    '\n', '\r', '\u{000b}', '\u{000c}', '\u{0085}', '\u{2028}', '\u{2029}',
];

/// Check that the remaining input has a proper statement separator
/// (newline, semicolon, comma, closing brace, or end-of-input)
/// before any non-whitespace code on the same line.
pub(super) fn has_statement_separator(mut rest: &str) -> bool {
    while let Some(ch) = rest.chars().next() {
        if ch == '#' {
            // An embedded comment, including its internal newlines, is not
            // a statement separator. A line comment consumes the line.
            if let Some(after) = crate::parser::helpers::skip_embedded_comment(rest)
                .or_else(|| crate::parser::helpers::skip_declarator_doc_comment(rest))
            {
                rest = after;
                continue;
            }
            return true;
        }
        // Unspace is no separator, whatever line breaks it holds.
        if ch == '\\' {
            let after = crate::parser::helpers::consume_unspace(rest);
            if after.len() == rest.len() {
                return false;
            }
            rest = after;
            continue;
        }
        match ch {
            // Valid separators: newline, semicolon, closing brace, comma,
            // or `#` (start of line comment, effectively end-of-statement)
            ';' | '}' | ',' => return true,
            ch if LINE_ENDS.contains(&ch) => return true,
            // Horizontal Unicode whitespace does not end the statement.
            ch if ch.is_whitespace() => rest = &rest[ch.len_utf8()..],
            // Any other non-whitespace on the same line -> missing separator
            _ => return false,
        }
    }
    // End of input is a valid separator
    true
}
