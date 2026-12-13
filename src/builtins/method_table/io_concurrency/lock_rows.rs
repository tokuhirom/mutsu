//! The rows of `Lock`, `Lock::Async`, `Lock::ConditionVariable` and
//! `Cancellation` (ADR-11276 §9.157): receivers that stand for live OS state
//! by an id into the runtime's tables (`lock-id`, `cond-id`,
//! `cancellation-id`).
//!
//! Each has an opaque dispatch shape (`DispatchShape::is_opaque`), so every
//! entry reaches the rows through the table. A handler reads the ids off a
//! snapshot of the attributes, so a method that blocks (`lock`, `wait`) or runs
//! user code (`protect`) holds no lock on them.

use crate::builtins::method_table::{CallFrameCtx, Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{AttrMap, RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

macro_rules! row {
    ($owner:literal, $name:literal, $handler:expr) => {
        row!($owner, $name, $handler, RowFlags::EFFECTS)
    };
    ($owner:literal, $name:literal, $handler:expr, $flags:expr) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 0,
            handler: $handler,
            flags: $flags,
            named: &[],
        }
    };
}

/// A row whose arguments its handler checks itself: `protect`'s one block
/// (anything else is `X::Multi::NoMatch`) and `wait`'s optional test.
const BLOCK_ARGS: RowFlags = RowFlags::SLURPY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::OBJECT_ARGS);

/// `protect`: [`BLOCK_ARGS`], and the type object reaches the handler, which
/// refuses it with the `X::Multi::NoMatch` of the multi's other candidates.
const PROTECT: RowFlags = BLOCK_ARGS.or(RowFlags::TYPE_OBJECT_OK);

pub(super) static ROWS: &[MethodRow] = &[
    row!(
        "Lock",
        "protect",
        Handler::Frame(protect_in_frame, protect),
        PROTECT
    ),
    row!("Lock", "lock", Handler::Interp(lock)),
    row!("Lock", "unlock", Handler::Interp(unlock)),
    row!("Lock", "condition", Handler::Narrow(condition)),
    row!(
        "Lock::Async",
        "protect",
        Handler::Frame(protect_in_frame, protect),
        PROTECT
    ),
    row!("Lock::Async", "lock", Handler::Interp(lock)),
    row!("Lock::Async", "unlock", Handler::Interp(unlock)),
    row!(
        "Lock::ConditionVariable",
        "wait",
        Handler::Interp(wait),
        BLOCK_ARGS
    ),
    row!("Lock::ConditionVariable", "signal", Handler::Narrow(signal)),
    row!(
        "Lock::ConditionVariable",
        "signal_all",
        Handler::Narrow(signal_all)
    ),
    row!("Cancellation", "cancel", Handler::Narrow(cancel)),
    row!("Cancellation", "cancelled", Handler::Narrow(cancelled)),
];

/// A snapshot of the receiver's attributes.
// Cost: O(a), a = attributes.
fn attrs(target: &Value) -> Option<AttrMap> {
    match target.view() {
        ValueView::Instance { attributes, .. } => Some(attributes.to_map()),
        _ => None,
    }
}

// The frame path (ADR-21132 D1): a block literal of the calling frame runs
// inline, reading and writing the frame's locals in place; any other block is
// called as the closure it is, as by the fallback (`exec_protect_block_inline`
// makes that choice). The inline run is an optimisation, so the two paths
// answer alike (`t/concurrency/thread-lock/lock-protect-frame-row-parity.t`).
// Cost: O(1) plus the wait for the lock and the block's own cost.
fn protect_in_frame(
    interp: &mut Interpreter,
    ctx: &CallFrameCtx<'_>,
    target: &Value,
    args: &[Value],
    _: Named<'_>,
) -> Answer {
    let code = ctx.code;
    Some(interp.lock_protect_with(target, args, |interp, block| {
        match interp.try_exec_simple_shared_protect_block(code, block)? {
            Some(value) => Ok(value),
            None => interp.exec_protect_block_inline(code, block),
        }
    }))
}

// The fallback: every entry without a frame (`call_method_with_values`,
// `.^find_method('protect')(...)`, `."$name"()`).
// Cost: O(1) plus the wait for the lock and the block's own cost.
fn protect(interp: &mut Interpreter, target: &Value, args: &[Value], _: Named<'_>) -> Answer {
    Some(interp.lock_protect_with(target, args, Interpreter::call_protect_block))
}

// Cost: O(1) plus the wait for the lock.
fn lock(interp: &mut Interpreter, target: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(interp.lock_lock(&attrs(target)?))
}

// Cost: O(1).
fn unlock(interp: &mut Interpreter, target: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(interp.lock_unlock(&attrs(target)?))
}

// Cost: O(1).
fn condition(target: &Value, _: &[Value]) -> Answer {
    Some(Interpreter::lock_condition(&attrs(target)?))
}

// Cost: O(1) per wake plus the test's cost.
fn wait(interp: &mut Interpreter, target: &Value, args: &[Value], _: Named<'_>) -> Answer {
    if args.len() > 1 {
        return Some(Err(
            crate::runtime::methods_signature_errors::builtin_method_no_match(target, "wait", args),
        ));
    }
    Some(interp.condition_wait(&attrs(target)?, args.first().cloned()))
}

// Cost: O(1).
fn signal(target: &Value, _: &[Value]) -> Answer {
    Some(Interpreter::condition_signal(&attrs(target)?, false))
}

// Cost: O(1).
fn signal_all(target: &Value, _: &[Value]) -> Answer {
    Some(Interpreter::condition_signal(&attrs(target)?, true))
}

// Cost: O(1) plus a bounded wait of at most 100 ms.
fn cancel(target: &Value, _: &[Value]) -> Answer {
    Some(Ok(Interpreter::cancellation_cancel(&attrs(target)?)))
}

// Cost: O(1).
fn cancelled(target: &Value, _: &[Value]) -> Answer {
    Some(Ok(Interpreter::cancellation_cancelled(&attrs(target)?)))
}
