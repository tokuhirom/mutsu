//! A keyword that takes a block or a statement, with nothing after it
//! (`do ;`, `my $x = try`, `loop`).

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

/// Refuses the keyword `name` when the statement, or the bracket around it,
/// ends at `rest`. A declared symbol of that name is no keyword.
// Cost: O(w + d), w = white space at `rest`, d = the open scopes.
pub(in crate::parser) fn refuse(name: &str, rest: &str) -> Result<(), PError> {
    let Some(operand) = operand_of(name) else {
        return Ok(());
    };
    let next = rest.trim_start();
    if !(next.is_empty() || next.starts_with([';', ')', ']', '}']))
        || crate::parser::stmt::simple::is_declared_symbol_name(name)
    {
        return Ok(());
    }
    if next.len() == rest.len() {
        let message = format!("Whitespace required after keyword '{name}'");
        return Err(PError::comp_adhoc_at(message, rest));
    }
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
    let at = if next.starts_with(';') { rest } else { next };
    Err(PError::fatal_with_exception_at(
        message,
        Box::new(exception),
        at,
    ))
}
