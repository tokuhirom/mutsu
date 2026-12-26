//! `nqp::OP`, which a program may write only where `use nqp` (or
//! `use MONKEY-GUTS`, or `use MONKEY`) is in effect.
//!
//! The pragma is lexical: a block's own `use nqp` ends with the block, and an
//! `EVAL` does not have that of the code around it.

use super::parse_result::PError;
use super::stmt::simple;
use crate::ast::compile_error::{CompileError, ErrAttr};
use std::cell::Cell;

thread_local! {
    /// The source being parsed is mutsu's own, which needs no pragma.
    static OWN_SOURCE: Cell<bool> = const { Cell::new(false) };
}

/// Runs `parse`, the parse of a source that belongs to mutsu.
// Cost: O(1), plus `parse`.
pub fn with_own_source<T>(parse: impl FnOnce() -> T) -> T {
    let outer = OWN_SOURCE.with(|own| own.replace(true));
    let result = parse();
    OWN_SOURCE.with(|own| own.set(outer));
    result
}

/// Whether `use MODULE` makes the ops available.
// Cost: O(1).
pub(in crate::parser) fn is_enabled_by(module: &str) -> bool {
    matches!(module, "nqp" | "MONKEY-GUTS" | "MONKEY")
}

/// The error of the op at the start of `input`, whose term ends at `rest`,
/// unless ops may be written here. A fragment is parsed away from its scope,
/// whose pragmas it does not know.
// Cost: O(1) for any other term, else O(l), l = length of the op's name.
pub(in crate::parser) fn refuse(input: &str, rest: &str) -> Option<PError> {
    let name = input.strip_prefix("nqp::")?;
    if OWN_SOURCE.with(Cell::get) || super::in_fragment_parse() || simple::nqp_pragma() {
        return None;
    }
    let end = name
        .find(|c: char| !(c.is_alphanumeric() || c == '_'))
        .unwrap_or(name.len());
    // `nqp::const::CCLASS_ALPHABETIC` needs no pragma.
    let op = name
        .get(..end)
        .filter(|op| !op.is_empty() && *op != "const")?;
    let message = format!("Could not find nqp::{op}, did you forget 'use nqp;' ?");
    let exception = CompileError::make_exception(
        "X::NQP::NotFound",
        &[
            ("op", ErrAttr::str_from(op)),
            ("message", ErrAttr::str(message.clone())),
        ],
    );
    let mut error = PError::fatal_with_exception(message, Box::new(exception));
    error.remaining_len = Some(rest.len());
    Some(error)
}
