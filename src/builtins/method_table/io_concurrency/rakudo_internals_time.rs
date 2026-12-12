//! `Rakudo::Internals.tai-from-posix(\posix, int $prefer-leap-second)`: the
//! TAI seconds of a POSIX time, which `Instant.from-posix` is built on and
//! Trait::Traced stamps its traces with (#21331).
//!
//! A class method of `Rakudo::Internals`, reached through its owner like the
//! other class-method rows (`class_methods`).

use super::super::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value};

pub(super) static ROWS: &[MethodRow] = &[MethodRow {
    owner: "Rakudo::Internals",
    name: "tai-from-posix",
    arity: 2,
    handler: Handler::Interp(tai_from_posix),
    flags: RowFlags::OWNER_ONLY
        .or(RowFlags::TYPE_OBJECT_OK)
        .or(RowFlags::CLASS_METHOD),
    named: &[],
}];

/// `Rakudo::Internals.tai-from-posix($posix, $prefer-leap-second)`: `$posix`
/// plus the TAI-UTC offset at it, in `$posix`'s own numeric type
/// (`crate::builtins::arith::tai_from_posix`).
// Cost: O(L), L = leap-second table entries.
fn tai_from_posix(
    _: &mut Interpreter,
    _: &Value,
    args: &[Value],
    _: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let posix = args.first()?;
    if let Err(err) = crate::runtime::utils::check_str_numeric(posix) {
        return Some(Err(err));
    }
    let prefer = args.get(1).is_some_and(Value::truthy);
    Some(Ok(crate::builtins::arith::tai_from_posix(posix, prefer)))
}
