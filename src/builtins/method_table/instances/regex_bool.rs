//! `Regex.Bool` (ADR-21132 D4, slice 1).
//!
//! Rakudo declares `Bool` on `Regex` itself: it matches the regex against the
//! `$_` of the scope the regex literal was written in, so the answer depends on
//! a topic, not only on the value. The row answers through
//! [`Interpreter::regex_bool`], the one routine every boolification site shares
//! (`?$re`, `if $re`, `$re.Bool`), so they cannot disagree about which topic
//! wins. `.so` and `.not` are `Mu`'s, which ask the receiver's `Bool`.
//!
//! A regex has no dispatch shape; the row is reached through its owner chain
//! (`code_class::owners_of`), like `Regex.ACCEPTS`.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

pub(super) static ROWS: &[MethodRow] = &[MethodRow {
    owner: "Regex",
    name: "Bool",
    arity: 0,
    handler: Handler::Interp(bool_),
    flags: RowFlags::OWNER_ONLY,
    named: &[],
}];

/// `Regex.Bool`: whether the regex matches its topic. An undefined topic
/// answers `False` silently, as `?$re` does and as rakudo's `.Bool` does
/// (#21463).
// Cost: O(m), m = one regex match against the topic.
fn bool_(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if !Interpreter::is_boolifying_regex(target) {
        // The method object of a grammar's token has no topic either.
        return matches!(target.view(), ValueView::Instance { .. }).then_some(Ok(Value::FALSE));
    }
    Some(interp.regex_bool(target, true).map(Value::truth))
}
