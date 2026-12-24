//! The rows of `WalkList`, the result of `.WALK(...)` (ADR-11276 §9.140):
//! `invoke` batch-calls the matched candidates, `reverse` and `quiet` answer
//! a derived `WalkList` with that flag changed.
//!
//! A `WalkList` has an opaque dispatch shape (`DispatchShape::is_opaque`), so
//! every call entry reaches the rows through the table; every other method of
//! a `WalkList` (`gist`, `isa`, ...) is the ordinary dispatch's.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value};

type Answer = Option<Result<Value, RuntimeError>>;

const OWN: RowFlags = RowFlags::ANY_ARGS
    .or(RowFlags::OBJECT_ARGS)
    .or(RowFlags::SLURPY)
    .or(RowFlags::ANY_NAMED);

/// The rows a `WalkList` inherits from `List` name the arguments they bind.
/// `ANY_NAMED` here would make every receiver's `.elems(:zzz)` leave its row
/// (`some_row_binds_named` looks at the rows of every owner).
const LIST: RowFlags = RowFlags::ANY_ARGS
    .or(RowFlags::OBJECT_ARGS)
    .or(RowFlags::SLURPY);

macro_rules! row {
    ($name:literal, $handler:ident) => {
        MethodRow {
            owner: "WalkList",
            name: $name,
            arity: 0,
            handler: Handler::Interp($handler),
            flags: OWN,
            named: &[],
        }
    };
}

/// A row answered by the list of matched candidates: a `WalkList` is a `List`
/// (rakudo: `class WalkList is List`).
macro_rules! list_row {
    ($name:literal) => {
        list_row!($name, &[])
    };
    ($name:literal, $named:expr) => {
        MethodRow {
            owner: "WalkList",
            name: $name,
            arity: 0,
            handler: Handler::Interp(|i, t, args, named| on_candidates(i, t, $name, args, named)),
            flags: LIST,
            named: $named,
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("invoke", invoke),
    row!("reverse", reverse),
    row!("quiet", quiet),
    list_row!("AT-POS"),
    list_row!("Array"),
    list_row!("Bool"),
    list_row!("EXISTS-POS"),
    list_row!("Int"),
    list_row!("List"),
    list_row!("Numeric"),
    list_row!("Seq"),
    list_row!("Slip"),
    list_row!("elems"),
    list_row!("end"),
    list_row!("first", &["end", "k", "v", "kv", "p"]),
    list_row!("flat", &["hammer"]),
    list_row!("gist"),
    list_row!("grep", &["k", "v", "kv", "p"]),
    list_row!("head"),
    list_row!("iterator"),
    list_row!("kv"),
    list_row!("list"),
    list_row!("map", crate::builtins::method_table::MAP_NAMED),
    list_row!("pairs"),
    list_row!("raku"),
    list_row!("skip"),
    list_row!("tail"),
    list_row!("values"),
];

/// `method` called on the list of matched candidates.
// Cost: O(c) to copy the list, c = matched candidates, plus the method's own.
fn on_candidates(
    i: &mut Interpreter,
    t: &Value,
    method: &str,
    args: &[Value],
    named: Named<'_>,
) -> Answer {
    let list = Value::array(crate::runtime::utils::value_to_list(t));
    let mut all = Vec::with_capacity(args.len() + named.pairs().len());
    all.extend(args.iter().cloned());
    all.extend(named.pairs().iter().cloned());
    Some(i.call_method_with_values(list, method, all))
}

// Cost: O(c), c = matched candidates (one call each).
fn invoke(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    let mut all = Vec::with_capacity(args.len() + named.pairs().len());
    all.extend(args.iter().cloned());
    all.extend(named.pairs().iter().cloned());
    Some(i.walk_list_invoke_direct(t, all))
}

// Cost: O(a), a = attributes of the WalkList (copied).
fn reverse(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(Interpreter::walk_list_with_flag(t, "reversed", true)))
}

// Cost: O(a), a = attributes of the WalkList (copied).
fn quiet(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(Interpreter::walk_list_with_flag(t, "quiet", true)))
}
