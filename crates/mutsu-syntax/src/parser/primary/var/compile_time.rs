//! The `$?NAME` variables whose value the parser knows: each is folded into a
//! literal where it is written, in code and in a string alike.

use super::scalar::compiler_var;
use crate::ast::{Expr, Literal};
use crate::parser::parse_result::PError;

/// The bits of a native `int`: `$?BITS`.
const BITS: i64 = 64;

/// The number of a language revision (`6.c` is 1): `$?LANGUAGE-REVISION`.
// Cost: O(1).
fn language_revision() -> i64 {
    match crate::parser::current_language_version().as_str() {
        version if version.starts_with("6.c") => 1,
        version if version.starts_with("6.e") => 3,
        _ => 2,
    }
}

/// The literal of a compiler variable whose value is the same all over a unit
/// (`?BITS`), for the parser and for a tree that names it.
// Cost: O(1).
pub(crate) fn unit_constant(name: &str) -> Option<Expr> {
    let value = match name {
        "?TABSTOP" => 8,
        "?BITS" => BITS,
        "?LANGUAGE-REVISION" => language_revision(),
        _ => return None,
    };
    Some(Expr::Literal(Literal::int(value)))
}

/// The literal the variable `name` (`?LINE`, without its `$`) written at
/// `at` stands for; `None` for a variable that has its value at run time.
// Cost: O(1), but O(n) for `$?SOURCE` and `$?FILE`, n = length of the text.
pub(in crate::parser) fn folded(name: &str, at: &str) -> Option<Expr> {
    if !name.starts_with('?') {
        return None;
    }
    let written = format!("${name}");
    if let Some(literal) = unit_constant(name) {
        return Some(compiler_var(literal, &written));
    }
    let literal = match name.strip_prefix('?')? {
        "LINE" => Literal::int(crate::parser::primary::current_line_number(at)),
        "SOURCE" => Literal::str(crate::parser::primary::unit_text()?),
        // The file of the unit being parsed, NOT the file that happens to be
        // running when the code is reached: a routine defined in a module
        // reports the module's own path. An `EVAL` and other synthesized
        // parses do not know it and look `?FILE` up at run time.
        "FILE" => Literal::str(crate::module_display_files::display_owned(
            crate::parser::stmt::simple::parser_source_file()?,
        )),
        _ => return None,
    };
    Some(compiler_var(Expr::Literal(literal), &written))
}

/// `$~nope`: a slang variable names one of the language's own grammars.
// TODO: `$*LANG.define_slang` ignores its name argument today, so only the
// built-in slangs exist; a module-defined one needs recording at parse time.
// Cost: O(1).
pub(super) fn reject_unknown_slang(slang: &str, input: &str) -> Result<(), PError> {
    if matches!(slang, "MAIN" | "Quote" | "Regex") {
        return Ok(());
    }
    Err(PError::fatal_at(
        format!("X::Comp::AdHoc: No grammar is known for slang '{slang}'"),
        input,
    ))
}
