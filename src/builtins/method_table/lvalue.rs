//! Lvalue rows (ADR-11276 §9.239): what `$obj.method = $value` does for a
//! built-in method Rakudo declares `is rw` (or backs with an `rw` attribute),
//! such as `IO::Handle.nl-out` or `Failure.handled`.
//!
//! A row is `(owner, name, store)`. The assignment path walks the receiver's
//! MRO most-derived first and runs the first row of the method's name whose
//! store answers; a store that does not apply to the receiver (a closed handle,
//! a class it does not cover) returns `None` and the walk goes on, and when no
//! row answers the assignment takes the rest of the lvalue path unchanged. The
//! stores are `Interpreter` methods (`runtime::methods_lvalue_rows`), one per
//! method, so a method assigned through any route has one implementation.

use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value};

/// One `$obj.method(args) = value` assignment, as the store sees it.
pub(crate) struct LvalueCall<'a> {
    /// The variable the receiver was read from, for a store that writes the
    /// updated instance back (`None` for an expression receiver).
    pub(crate) target_var: Option<&'a str>,
    pub(crate) target: &'a Value,
    /// The method call's own arguments (`$obj.method(args) = value`).
    pub(crate) args: &'a [Value],
    pub(crate) value: &'a Value,
}

type Store = fn(&mut Interpreter, &LvalueCall<'_>) -> Option<Result<Value, RuntimeError>>;

/// An lvalue row: assigning to `owner`'s method `name`.
pub(crate) struct LvalueRow {
    pub(crate) owner: &'static str,
    pub(crate) name: &'static str,
    store: Store,
}

macro_rules! row {
    ($owner:literal, $name:literal, $store:path) => {
        LvalueRow {
            owner: $owner,
            name: $name,
            store: $store,
        }
    };
}

pub(crate) static ROWS: &[LvalueRow] = &[
    row!("Failure", "handled", Interpreter::lvalue_failure_handled),
    row!(
        "IO::Handle",
        "out-buffer",
        Interpreter::lvalue_handle_out_buffer
    ),
    row!("IO::Handle", "nl-in", Interpreter::lvalue_handle_nl_in),
    row!("IO::Handle", "nl-out", Interpreter::lvalue_handle_nl_out),
    row!("IO::Handle", "chomp", Interpreter::lvalue_handle_chomp),
    row!(
        "IO::Handle",
        "encoding",
        Interpreter::lvalue_handle_encoding
    ),
    row!(
        "IO::Socket::INET",
        "nl-in",
        Interpreter::lvalue_handle_nl_in
    ),
];

/// Run the first lvalue row of `method` along the MRO of `class` (the
/// receiver instance's class, most-derived first) whose store answers the
/// assignment; `None` when none does.
// Cost: O(r) to decline a name no row has, r = lvalue rows (a handful);
// otherwise one MRO read and O(d * r), d = MRO depth, plus the store's own cost.
pub(crate) fn invoke_lvalue(
    interp: &mut Interpreter,
    class: &str,
    method: &str,
    call: &LvalueCall<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if !ROWS.iter().any(|row| row.name == method) {
        return None;
    }
    let mro: std::sync::Arc<[Symbol]> = interp.class_mro(class);
    for owner in mro.iter() {
        let owner = owner.as_str();
        for row in ROWS
            .iter()
            .filter(|row| row.owner == owner && row.name == method)
        {
            if let Some(result) = (row.store)(interp, call) {
                return Some(result);
            }
        }
    }
    None
}
