//! A keyword that takes a block or a statement, with nothing after it
//! (`do ;`, `my $x = try`, `loop`) or no white space (`do{ 1 }`, `if.foo { }`).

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
    }) && !rest.starts_with("=>")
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
        && !next.starts_with("=>")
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
