//! `Routine`'s `gist` and `raku`, `Block`'s `raku` (ADR-12523 slice 7), and
//! `Code`'s `callwith` and `nextwith` (ADR-11276 §9.234).
//!
//! A code object is a `&name` handle on a routine the registry holds
//! (`ValueView::Routine`) or a `Sub` carrying its own data, and the two render
//! from different state (`Interpreter::routine_handle_render` and
//! `Interpreter::sub_render`, `runtime/methods_code_render.rs`). The rows are
//! reached through the owner chain of [`super::code_class::owners_of`] from the
//! callable dispatch. Any other receiver (a method object, a regex) declines,
//! and takes the dispatch it took before.
//!
//! Rakudo declares neither `callwith` nor `nextwith` as a method, but roast
//! calls both on a code object (`S06-advanced/wrap.t`, `S04-statements/goto.t`):
//! `&f.callwith(...)` calls the routine with the arguments, and
//! `&f.nextwith(...)` calls it in the caller's frame and returns from that frame
//! with its value.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

const NULLARY: RowFlags = RowFlags::OWNER_ONLY;
const CALL: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::OBJECT_ARGS)
    .or(RowFlags::JUNCTION_ARGS)
    .or(RowFlags::SLURPY)
    .or(RowFlags::ANY_NAMED);

macro_rules! row {
    ($owner:literal, $name:literal, $flags:expr, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 0,
            handler: Handler::Interp($handler),
            flags: $flags,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("Routine", "gist", NULLARY, gist),
    row!("Routine", "raku", NULLARY, raku),
    row!("Block", "raku", NULLARY, raku),
    row!("Code", "callwith", CALL, callwith),
    row!("Code", "nextwith", CALL, nextwith),
];

// Cost: as `Interpreter::routine_handle_render` / `Interpreter::sub_render`.
fn gist(interp: &mut Interpreter, target: &Value, _: &[Value], _: Named<'_>) -> Answer {
    render(interp, target, "gist")
}

// Cost: as `Interpreter::routine_handle_render` / `Interpreter::sub_render`.
fn raku(interp: &mut Interpreter, target: &Value, _: &[Value], _: Named<'_>) -> Answer {
    render(interp, target, "raku")
}

/// The rendering of a `&name` handle or a `Sub`; `None` for any other
/// receiver, or a form the renderer leaves to the generic dispatch.
// Cost: O(p) to render a signature of p parameters; a multi dispatcher's proto
// form is O(c * p) over its c candidates.
fn render(interp: &mut Interpreter, target: &Value, method: &str) -> Answer {
    match target.view() {
        ValueView::Routine { name, package, .. } => interp.routine_handle_render(
            target,
            &name.resolve(),
            &package.resolve(),
            method,
        ),
        ValueView::Sub(data) => interp.sub_render(target, &data, method),
        _ => None,
    }
}

/// `Code.callwith(|args)`: the routine called with the arguments.
// Cost: the call's own cost.
fn callwith(interp: &mut Interpreter, target: &Value, args: &[Value], named: Named<'_>) -> Answer {
    if !matches!(target.view(), ValueView::Sub(_)) {
        return None;
    }
    Some(interp.call_sub_value(target.clone(), joined(args, named)))
}

/// `Code.nextwith(|args)`: the routine called in the caller's frame, whose
/// value the current frame returns.
// Cost: the call's own cost.
fn nextwith(interp: &mut Interpreter, target: &Value, args: &[Value], named: Named<'_>) -> Answer {
    if !matches!(target.view(), ValueView::Sub(_)) {
        return None;
    }
    Some(interp.sub_nextwith(target, joined(args, named)))
}

/// The positional arguments followed by the named ones, as the call binds them.
// Cost: O(a), a = arguments.
fn joined(args: &[Value], named: Named<'_>) -> Vec<Value> {
    let mut all = args.to_vec();
    all.extend_from_slice(named.pairs());
    all
}
