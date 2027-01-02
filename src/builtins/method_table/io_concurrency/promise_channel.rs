//! The rows of `Promise`, `Promise::Vow` and `Channel` (ADR-11276 §9.118).
//!
//! A promise and a channel are native value kinds (`ValueView::Promise`,
//! `ValueView::Channel`) shared between threads; a vow is a `Promise::Vow`
//! instance holding its promise. Each has an opaque dispatch shape
//! (`DispatchShape::is_opaque`), so every call entry reaches the rows through
//! the table; an instance of a user subclass is answered on the promise or
//! channel it carries ([`receiver_of`]).
//! The implementations are `Interpreter` methods in `runtime/methods_promise.rs`.

use super::super::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::{Interpreter, PromiseChain};
use crate::value::{RuntimeError, SharedChannel, SharedPromise, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

/// A row of `$owner` reached through its owner, needing the interpreter.
macro_rules! row {
    ($owner:literal, $name:literal, $arity:literal, $handler:ident, $named:expr) => {
        MethodRow {
            named: $named,
            ..row!($owner, $name, $arity, $handler)
        }
    };
    ($owner:literal, $name:literal, $arity:literal, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: $arity,
            handler: Handler::Interp($handler),
            flags: RowFlags::ANY_ARGS.or(RowFlags::OBJECT_ARGS),
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("Promise", "get-await-handle", 0, promise_await_handle),
    row!("Promise", "result", 0, promise_result),
    row!("Promise", "status", 0, promise_status),
    row!("Promise", "scheduler", 0, promise_scheduler),
    row!("Promise", "then", 1, promise_then, &["synchronous"]),
    row!("Promise", "andthen", 1, promise_andthen, &["synchronous"]),
    row!("Promise", "orelse", 1, promise_orelse, &["synchronous"]),
    row!("Promise", "keep", 0, promise_keep),
    row!("Promise", "keep", 1, promise_keep),
    row!("Promise", "break", 0, promise_break),
    row!("Promise", "break", 1, promise_break),
    row!("Promise", "cause", 0, promise_cause),
    row!("Promise", "Bool", 0, promise_bool),
    row!("Promise", "vow", 0, promise_vow),
    row!("Promise", "Supply", 0, promise_supply),
    row!("Promise::Vow", "keep", 0, vow_keep),
    row!("Promise::Vow", "keep", 1, vow_keep),
    row!("Promise::Vow", "break", 0, vow_break),
    row!("Promise::Vow", "break", 1, vow_break),
    row!("Channel", "get-await-handle", 0, channel_await_handle),
    row!("Supply", "get-await-handle", 0, supply_await_handle),
    row!("Channel", "send", 1, channel_send),
    row!("Channel", "receive", 0, channel_receive),
    row!("Channel", "poll", 0, channel_poll),
    row!("Channel", "close", 0, channel_close),
    row!("Channel", "fail", 0, channel_fail),
    row!("Channel", "fail", 1, channel_fail),
    row!("Channel", "list", 0, channel_list),
    row!("Channel", "closed", 0, channel_closed),
    MethodRow {
        owner: "Channel",
        name: "elems",
        arity: 0,
        handler: Handler::Narrow(channel_elems),
        // A live channel: another thread may send between two reads.
        flags: RowFlags::EFFECTS,
        named: &[],
    },
    row!("Channel", "Supply", 0, channel_supply),
];

/// `Any`'s list coercions (`self.list.METHOD`) a `Channel` inherits: the
/// interpreter answers them as `Interpreter::channel_list_coercion`.
pub(crate) const CHANNEL_LIST_COERCIONS: [&str; 3] = ["Seq", "List", "Array"];

/// The attribute an instance of a user subclass of `Promise` keeps its native
/// promise in (#13634), as `is Pair` subclasses keep their `Pair`
/// (`builtins::native_base`).
pub(crate) const PROMISE_PAYLOAD: &str = "__mutsu_promise_value";

/// The attribute an instance of a user subclass of `Channel` keeps its native
/// channel in (#13634).
pub(crate) const CHANNEL_PAYLOAD: &str = "__mutsu_channel_value";

/// The value the rows answer `target` on: a promise or a channel itself, or
/// the native promise or channel an instance of a user subclass carries
/// ([`PROMISE_PAYLOAD`], [`CHANNEL_PAYLOAD`]): Rakudo's subclass inherits
/// every method of its base. `None` for any other value.
// Cost: O(1), plus one attribute read for an instance.
pub(crate) fn receiver_of(target: &Value) -> Option<Value> {
    match target.view() {
        ValueView::Promise(_) | ValueView::Channel(_) => Some(target.clone()),
        ValueView::Instance { attributes, .. } => {
            let attributes = attributes.as_map();
            attributes
                .get(PROMISE_PAYLOAD)
                .or_else(|| attributes.get(CHANNEL_PAYLOAD))
                .cloned()
        }
        _ => None,
    }
}

/// The receiver's promise, marked observed (an unobserved broken promise
/// warns when it is collected).
// Cost: O(1).
fn promise(target: &Value) -> Option<SharedPromise> {
    let ValueView::Promise(shared) = target.view() else {
        return None;
    };
    shared.mark_observed();
    Some(shared.clone())
}

/// The promise a vow holds.
// Cost: O(1).
fn vowed(target: &Value) -> Option<SharedPromise> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let promise = attributes.as_map().get(crate::sym!("promise"))?.clone();
    let ValueView::Promise(shared) = promise.view() else {
        return None;
    };
    Some(shared.clone())
}

/// The receiver's channel.
// Cost: O(1).
fn channel(target: &Value) -> Option<SharedChannel> {
    let ValueView::Channel(ch) = target.view() else {
        return None;
    };
    Some(ch.clone())
}

/// `Promise.get-await-handle`: an `Awaitable::Handle` (ADR-15519), built by the
/// prelude's `MUTSU_AWAIT::promise-handle`. Without the prelude (no unit
/// mentions the protocol) the promise itself stands in for the handle.
// Cost: O(1).
fn promise_await_handle(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    let native = Value::promise(promise(t)?);
    if i.has_function("MUTSU_AWAIT::promise-handle") {
        return Some(i.call_function("MUTSU_AWAIT::promise-handle", vec![native]));
    }
    Some(Ok(native))
}

/// `Promise.result`.
// Cost: O(1) after the wait.
fn promise_result(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    let shared = promise(t)?;
    Some(i.promise_result(&shared))
}

/// `Promise.status`: a `PromiseStatus` value.
// Cost: O(1).
fn promise_status(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    let shared = promise(t)?;
    Some(Ok(Interpreter::promise_status_value(&shared.status())))
}

/// `Promise.scheduler`.
// Cost: O(1).
fn promise_scheduler(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    let shared = promise(t)?;
    Some(Ok(i.promise_scheduler_value(&shared)))
}

/// `Promise.then` / `.andthen` / `.orelse` (`Interpreter::promise_chain`),
/// with rakudo's `:synchronous`.
// Cost: O(1) excluding the callback, which runs user code.
fn chain(
    i: &mut Interpreter,
    t: &Value,
    how: PromiseChain,
    args: &[Value],
    named: Named<'_>,
) -> Answer {
    let shared = promise(t)?;
    let block = args.first().cloned().unwrap_or(Value::NIL);
    let synchronous = named.get("synchronous").is_some_and(Value::truthy);
    Some(i.promise_chain(&shared, how, block, synchronous))
}

/// `Promise.then(&code)`: runs the block whatever the status.
// Cost: O(1) excluding the callback, which runs user code.
fn promise_then(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    chain(i, t, PromiseChain::Then, args, named)
}

/// `Promise.andthen(&code)`: runs the block on a kept promise.
// Cost: O(1) excluding the callback, which runs user code.
fn promise_andthen(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    chain(i, t, PromiseChain::AndThen, args, named)
}

/// `Promise.orelse(&code)`: runs the block on a broken promise.
// Cost: O(1) excluding the callback, which runs user code.
fn promise_orelse(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    chain(i, t, PromiseChain::OrElse, args, named)
}

/// `Promise.keep($value?)`.
// Cost: O(s), s = the resolution's subscribers.
fn promise_keep(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let shared = promise(t)?;
    let answer = i.promise_keep_or_break(&shared, true, args.first().cloned());
    if answer.is_ok() {
        shared.await_without_container();
    }
    Some(answer)
}

/// `Promise.break($reason?)`.
// Cost: O(s), s = the resolution's subscribers.
fn promise_break(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let shared = promise(t)?;
    let reason = args.first().map(|reason| break_reason(i, reason));
    Some(i.promise_keep_or_break(&shared, false, reason))
}

/// The argument of `.break` as the promise keeps it: an object that is no
/// exception becomes the payload of one here, a plain value where the cause is
/// read.
// Cost: as `Interpreter::as_exception_value` for an object; else O(1).
fn break_reason(i: &mut Interpreter, reason: &Value) -> Value {
    if crate::runtime::promise_errors::is_exception_object(reason) {
        i.as_exception_value(reason.clone())
    } else {
        reason.clone()
    }
}

/// `Promise.cause`.
// Cost: O(1).
fn promise_cause(interp: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    let shared = promise(t)?;
    Some(interp.promise_cause(&shared))
}

/// `Promise.Bool`: whether the promise is resolved.
// Cost: O(1).
fn promise_bool(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(Value::truth(promise(t)?.is_resolved())))
}

/// `Promise.Supply`: emits the result then is done, or quits with the cause.
// Cost: O(1).
fn promise_supply(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(Interpreter::make_promise_supply(&promise(t)?)))
}

/// `Promise.vow`.
// Cost: O(1).
fn promise_vow(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    let shared = promise(t)?;
    Some(Interpreter::promise_vow(&shared, t))
}

/// `Promise::Vow.keep($value)`: holding the vow is the permission, so only an
/// already-settled promise is an error.
// Cost: O(s), s = the resolution's subscribers.
fn vow_keep(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    vow_resolve(i, t, args, true)
}

/// `Promise::Vow.break($reason)`.
// Cost: O(s), s = the resolution's subscribers.
fn vow_break(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    vow_resolve(i, t, args, false)
}

/// Resolve the promise of the vow `t` with the argument, which only the
/// methods of the promise itself may leave out.
// Cost: O(s), s = the resolution's subscribers.
fn vow_resolve(i: &mut Interpreter, t: &Value, args: &[Value], kept: bool) -> Answer {
    let shared = vowed(t)?;
    let Some(value) = args.first() else {
        return Some(Err(RuntimeError::new(
            "Too few positionals passed; expected 2 arguments but got 1",
        )));
    };
    let value = if kept {
        value.clone()
    } else {
        break_reason(i, value)
    };
    let answer = i.promise_resolve_through_vow(&shared, kept, Some(value));
    if kept && answer.is_ok() {
        shared.await_without_container();
    }
    Some(answer)
}

/// `Channel.get-await-handle`.
// Cost: O(1).
fn channel_await_handle(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    let native = Value::channel(channel(t)?);
    if i.has_function("MUTSU_AWAIT::channel-handle") {
        return Some(i.call_function("MUTSU_AWAIT::channel-handle", vec![native]));
    }
    Some(Ok(native))
}

/// `Supply.get-await-handle`: the prelude's `MUTSU_AWAIT::supply-handle`
/// (ADR-15519). The prelude is present whenever the unit names the protocol,
/// which a call spelled `get-await-handle` always does; otherwise the row
/// declines.
// Cost: O(1).
fn supply_await_handle(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    if !matches!(t.view(), ValueView::Instance { .. }) {
        return None;
    }
    if i.has_function("MUTSU_AWAIT::supply-handle") {
        return Some(i.call_function("MUTSU_AWAIT::supply-handle", vec![t.clone()]));
    }
    None
}

/// `Channel.send($value)`.
// Cost: O(v * t), v = values the pump moves, t = the channel's taps.
fn channel_send(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let ch = channel(t)?;
    Some(i.channel_send(&ch, args.first().cloned().unwrap_or(Value::NIL)))
}

/// `Channel.receive`.
// Cost: O(1) after the wait.
fn channel_receive(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Interpreter::channel_receive(&channel(t)?))
}

/// `Channel.poll`: the next value if one is queued, else `Nil`.
// Cost: O(1).
fn channel_poll(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(channel(t)?
        .poll_result()
        .ok()
        .flatten()
        .unwrap_or(Value::NIL)))
}

/// `Channel.close`.
// Cost: O(v * t), v = values still queued, t = the channel's taps.
fn channel_close(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    let ch = channel(t)?;
    Some(i.channel_close(&ch, None))
}

/// `Channel.fail($reason)`.
// Cost: O(v * t), v = values still queued, t = the channel's taps.
fn channel_fail(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let ch = channel(t)?;
    let Some(reason) = args.first().cloned() else {
        return Some(Err(RuntimeError::new(
            crate::runtime::types::arity_message::too_few_positionals(2, Some(2), 1),
        )));
    };
    // A closed channel stays as it is.
    if !ch.can_send() {
        return Some(Ok(Value::NIL));
    }
    Some(i.channel_close(&ch, Some(reason)))
}

/// `Channel.list`.
// Cost: O(1).
fn channel_list(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(Interpreter::channel_list(&channel(t)?)))
}

/// `Channel.closed`: a promise kept once the channel is closed.
// Cost: O(1).
fn channel_closed(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(Value::promise(channel(t)?.closed_promise())))
}

/// `Channel.elems`: a channel has no element count (Rakudo's `Failure`).
// Cost: O(1).
pub(crate) fn channel_elems(t: &Value, _: &[Value]) -> Answer {
    channel(t)?;
    Some(Ok(RuntimeError::adhoc_failure(
        "Cannot determine number of elements on a Channel",
    )))
}

/// `Channel.Supply`: an on-demand supply whose taps compete for the queue.
// Cost: O(1).
fn channel_supply(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(Ok(Interpreter::make_channel_supply(&channel(t)?)))
}
