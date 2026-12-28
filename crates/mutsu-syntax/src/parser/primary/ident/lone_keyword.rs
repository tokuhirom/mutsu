//! A keyword that takes a block or a statement, with nothing after it
//! (`do ;`, `my $x = try`, `loop`) or no white space (`do{ 1 }`, `if.foo { }`).

use crate::ast::Expr;
use crate::parser::fat_arrow::FatArrow;
use crate::parser::parse_result::PError;

/// What the keyword `name` misses when nothing follows it.
// Cost: O(1).
fn operand_of(name: &str) -> Option<&'static str> {
    Some(match name {
        "loop" | "repeat" => "block",
        "do" | "gather" | "try" | "quietly" | "start" | "once" | "react" | "supply" | "eager"
        | "lazy" | "hyper" | "race" | "sink" => "block or statement",
        _ if crate::ast::PhaserKind::is_phaser_keyword(name)
            && !matches!(name, "CATCH" | "CONTROL") =>
        {
            "block or statement"
        }
        _ => return None,
    })
}

/// Whether a statement or a statement modifier starts with the keyword `name`.
// Cost: O(1).
fn leads_statement(name: &str) -> bool {
    matches!(
        name,
        "if" | "unless"
            | "while"
            | "until"
            | "for"
            | "given"
            | "when"
            | "with"
            | "without"
            | "default"
            | "whenever"
            | "CATCH"
            | "CONTROL"
    ) || operand_of(name).is_some()
}

/// Whether `rest` goes on right behind a word in a way that ends the word (as
/// the end of the source does) but is not what may follow a keyword: neither white space, nor a call's `(`, nor
/// a longer name, nor the `=>` of a pair.
// Cost: O(1).
fn is_glued(rest: &str) -> bool {
    !rest.starts_with(|c: char| {
        c.is_whitespace() || c.is_alphanumeric() || matches!(c, '(' | '_' | '-' | '\'' | '\\' | '#')
    }) && !rest.starts_with_fat_arrow()
        && !rest.starts_with("::")
        && !is_label_colon(rest)
}

/// Whether `rest` is the `:` of a label (`default: say 1`).
// Cost: O(1).
fn is_label_colon(rest: &str) -> bool {
    rest.strip_prefix(':')
        .is_some_and(|after| after.is_empty() || after.starts_with(char::is_whitespace))
}

/// Whether the word at `at` is the first of a statement, or of an item behind a
/// comma, where a statement modifier can stand.
// Cost: O(1), a fixed number of characters is read.
fn opens_statement(at: &str) -> bool {
    crate::parser::primary::source_chars_before(at, 20)
        .trim_end()
        .ends_with(['(', '[', '{', ';', ','])
}

/// Whether `name` is, or may be, a symbol of the program and no keyword.
// Cost: O(s), s = the open scopes.
fn is_symbol(name: &str) -> bool {
    crate::parser::stmt::simple::is_declared_symbol_name(name)
        || crate::parser::stmt::simple::has_unknown_imports()
}

/// Whether the keyword `name` with a glued `-` behind it is no keyword but a
/// routine something is subtracted from (`do-1`).
// Cost: O(1).
pub(super) fn is_minuend(name: &str, rest: &str) -> bool {
    rest.starts_with('-')
        && !rest.starts_with("->")
        && operand_of(name).is_some()
        && !is_symbol(name)
}

/// Refuses the keyword `name` of a statement, a statement prefix or a statement
/// modifier when no white space follows it. A declared symbol of that name is
/// no keyword.
// Cost: O(1); O(d) for a refusal, d = the open scopes.
pub(in crate::parser) fn refuse_glued(name: &str, rest: &str) -> Result<(), PError> {
    if !is_glued(rest) || !leads_statement(name) || is_symbol(name) {
        return Ok(());
    }
    let message = format!("Whitespace required after keyword '{name}'");
    Err(PError::comp_adhoc_at(message, rest))
}

/// Refuses the keyword `name` when no white space follows it, or when the
/// statement, or the bracket around it, ends at `rest`. A declared symbol of
/// that name is no keyword.
// Cost: O(w + d), w = white space at `rest`, d = the open scopes.
pub(in crate::parser) fn refuse(name: &str, at: &str, rest: &str) -> Result<(), PError> {
    let operand = operand_of(name);
    // `my $x = default;`: a word that only starts a statement is a routine's
    // name in a term. Behind a bracket it does start one: `(default)`.
    if operand.is_some() || is_glued(rest) && leads_statement(name) && opens_statement(at) {
        refuse_glued(name, rest)?;
    }
    let Some(operand) = operand else {
        return Ok(());
    };
    let next = rest.trim_start();
    // `loop 5`: its block, or a `loop (...)` header, comes first.
    if matches!(name, "loop" | "repeat")
        && next.len() < rest.len()
        && !next.is_empty()
        && !next.starts_with(['{', '(', '#', ';', ')', ']', '}'])
        && !next.starts_with_fat_arrow()
        && !(name == "repeat" && (next.starts_with(['w', 'u']) || is_pointy(next)))
        && !is_symbol(name)
    {
        return Err(missing(operand, rest));
    }
    if !(next.is_empty() || next.starts_with([';', ')', ']', '}'])) || is_symbol(name) {
        return Ok(());
    }
    if next.len() == rest.len() {
        let message = format!("Whitespace required after keyword '{name}'");
        return Err(PError::comp_adhoc_at(message, rest));
    }
    let at = if next.starts_with(';') { rest } else { next };
    Err(missing(operand, at))
}

/// Whether a pointy block starts `text`.
// Cost: O(1).
fn is_pointy(text: &str) -> bool {
    text.starts_with("->") || text.starts_with("<->")
}

/// rakudo's "Missing block" of a keyword, shown at `at`.
// Cost: O(1).
fn missing(operand: &str, at: &str) -> PError {
    let message = format!("Missing {operand}");
    let exception = crate::ast::compile_error::CompileError::make_exception(
        "X::Syntax::Missing",
        &[
            (
                "what",
                crate::ast::compile_error::ErrAttr::str_from(operand),
            ),
            (
                "message",
                crate::ast::compile_error::ErrAttr::str(message.clone()),
            ),
        ],
    );
    PError::fatal_with_exception_at(message, Box::new(exception), at)
}

/// Whether a statement may start at `input`, going by the text before it: a
/// bracket or a separator, or a prefix that takes a statement (`do if ...`).
// Cost: O(g + l), g = white space and comments before `input`, l = the line
// before those.
pub(super) fn statement_may_start(input: &str) -> bool {
    crate::parser::primary::with_text_before(input, |before| {
        let Some(last) = before.chars().next_back() else {
            return true;
        };
        if matches!(last, '(' | '[' | '{' | '}' | ';' | ':') {
            return true;
        }
        let word_at = before
            .char_indices()
            .rev()
            .take_while(|(_, c)| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
            .last()
            .map_or(before.len(), |(at, _)| at);
        let word = &before[word_at..];
        !matches!(word, "loop" | "repeat")
            && operand_of(word).is_some()
            && !before[..word_at].ends_with(['$', '@', '%', '&', '.', ':'])
    })
    .unwrap_or(true)
}

/// Whether a word stands before `input`, which a statement modifier may follow
/// (`return if $x`).
// Cost: as `statement_may_start`.
fn follows_word(input: &str) -> bool {
    crate::parser::primary::with_text_before(input, |before| {
        before.ends_with(|c: char| c.is_alphanumeric() || c == '_')
    })
    .unwrap_or(true)
}

/// Whether the keyword `name` at `input` stands where only a term may, and a
/// routine of that name is declared (`sub if($x) { ... }; my $y = if 5`).
// Cost: O(d) as `is_user_declared_sub`, then as `statement_may_start`.
pub(super) fn names_declared_routine(name: &str, input: &str) -> bool {
    leads_statement(name)
        && crate::parser::stmt::simple::is_user_declared_sub(name)
        && !statement_may_start(input)
        && !follows_word(input)
}

/// The call that the keyword `name` at `input` makes behind an operator that
/// lacks its right side (`$x ++ if 1`, `$x * if 1`): rakudo reads the word as a
/// routine there, which it does not find. `None` in front of a block, and
/// where a statement modifier may stand. `rest` is the text behind the word.
// Cost: as `statement_may_start`, plus a parse of the argument.
pub(super) fn as_operand<'a>(name: &str, input: &str, rest: &'a str) -> Option<(&'a str, Expr)> {
    let argument = rest.trim_start_matches([' ', '\t']);
    let modifier = crate::parser::stmt::is_stmt_modifier_keyword(input);
    if argument.len() == rest.len() || argument.is_empty() || !modifier {
        return None;
    }
    let behind_infix = crate::parser::primary::with_text_before(input, |before| {
        let term = before
            .trim_end()
            .trim_end_matches(|c: char| "+-*/%~ \t".contains(c));
        term.len() < before.trim_end().len() && crate::parser::source_ends_with_term(term)
    })?;
    if !behind_infix {
        return None;
    }
    let (after, argument) = super::listop::parse_listop_arg(argument).ok()?;
    let block = after.trim_start().starts_with(['{', '-']);
    (!block).then(|| {
        let call = Expr::Call {
            name: crate::symbol::Symbol::intern(name),
            args: vec![argument],
            listop: true,
        };
        (after, call)
    })
}

/// Refuses a control statement that is written where only a term may stand
/// (`my $x = if $y { 1 }`): the word is the name of a list operator there, and
/// the block a second term. `input` starts with the keyword `name`.
// Cost: as `statement_may_start`.
pub(super) fn refuse_statement_as_term(name: &str, input: &str) -> Result<(), PError> {
    if statement_may_start(input) {
        return Ok(());
    }
    use crate::ast::compile_error::{CompileError, ErrAttr};
    let adhoc = |message: &str| {
        CompileError::make_exception(
            "X::Comp::AdHoc",
            &[
                ("payload", ErrAttr::str(message.to_string())),
                ("message", ErrAttr::str(message.to_string())),
            ],
        )
    };
    let sorry = format!(
        "Word '{name}' interpreted as a listop; please use 'do {name}' to introduce \
         the statement control word"
    );
    let stray = "Unexpected block in infix position (two terms in a row)";
    let message = format!("{sorry}\n{stray}");
    let group = CompileError::make_comp_group(
        message.clone(),
        Some(adhoc(stray)),
        vec![adhoc(&sorry)],
        vec![],
    );
    Err(PError::fatal_with_exception_at(
        message,
        Box::new(group),
        &input[name.len()..],
    ))
}
