//! What a nested `whenever` receives while its `supply` block is being tapped
//! (#23795).
//!
//! A supply block runs one handler at a time. Rakudo holds the block's lock
//! while it opens the block's sources, and a handler that is called by a
//! holder of the lock is queued behind it. So a `whenever` written in the body
//! of another one taps its source at once, but its body, `LAST` and `QUIT` run
//! only after every source of the block has been opened, in the order the
//! events came: `whenever 1, 2 { emit $_; whenever 9 { emit $_ } }` emits
//! `1 2 9 9`.
//!
//! mutsu opens the sources in the marker loop of `native_supply_mut_unhooked`.
//! While that loop runs, a queue is open for the block's emitter; the
//! callbacks of a nested `whenever` go in as events, and the loop runs them
//! when it is through ([`Interpreter::run_setup_queue`]). An event of another
//! thread's source goes in too, and is run in its turn.
//!
//! The same holds while a handler of the block runs (#23406): whatever that
//! handler, or a tap it emits to, sends to a `whenever` of the block waits
//! until the handler has returned ([`Interpreter::run_block_handler`]).

use crate::runtime::methods_promise_scheduler::setup_event_block;
use crate::runtime::native_methods::{supplier_block_is_closed, supplier_done_call_count, supplier_status};
use crate::runtime::supply_emit_frame::EmitFrame;
use crate::runtime::{Interpreter, RuntimeError};
use crate::value::Value;
use std::cell::RefCell;
use std::collections::{HashMap, VecDeque};
use std::sync::{Mutex, OnceLock};

/// Which callback of a `whenever` an event is for.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum SetupEventKind {
    Emit = 0,
    Done = 1,
    Quit = 2,
}

/// Something that happened to a `whenever` of a block and waits for its turn.
pub(crate) enum SetupEvent {
    /// A callback of the `whenever` is due.
    Call {
        kind: SetupEventKind,
        callback: Value,
        args: Vec<Value>,
    },
    /// The supplier the `whenever` listens to has quit.
    SourceQuit { supplier_id: u64, reason: Value },
}

thread_local! {
    /// The blocks (by their emitter's supplier) of which this thread is
    /// running a handler, the innermost last.
    static RUNNING: RefCell<Vec<u64>> = const { RefCell::new(Vec::new()) };
}

/// This thread runs a handler of one block while the value lives.
struct RunningHandler;

impl RunningHandler {
    // Cost: O(1) amortized.
    fn enter(emitter_id: u64) -> Self {
        RUNNING.with_borrow_mut(|running| running.push(emitter_id));
        Self
    }
}

impl Drop for RunningHandler {
    fn drop(&mut self) {
        RUNNING.with_borrow_mut(|running| running.pop());
    }
}

/// Is this thread inside a handler of the block of `emitter_id`?
// Cost: O(h), h = handlers running on this thread.
fn runs_handler_of(emitter_id: u64) -> bool {
    RUNNING.with_borrow(|running| running.contains(&emitter_id))
}

/// Queue `event` when this thread is inside a handler of the block of
/// `emitter_id`; hands it back when it can run now.
// Cost: O(h), h = handlers running on this thread.
pub(crate) fn wait_for_running_handler(emitter_id: u64, event: SetupEvent) -> Result<(), SetupEvent> {
    if !runs_handler_of(emitter_id) {
        return Err(event);
    }
    match queues().lock() {
        Ok(mut map) => match map.get_mut(&emitter_id) {
            Some(queue) => {
                queue.push_back(event);
                Ok(())
            }
            None => Err(event),
        },
        Err(_) => Err(event),
    }
}

fn queues() -> &'static Mutex<HashMap<u64, VecDeque<SetupEvent>>> {
    static MAP: OnceLock<Mutex<HashMap<u64, VecDeque<SetupEvent>>>> = OnceLock::new();
    MAP.get_or_init(|| Mutex::new(HashMap::new()))
}

/// The open queue of one supply block, closed when dropped.
pub(crate) struct SetupQueue {
    emitter_id: u64,
    /// Whether this value opened the queue; a second tap of a shared emitter
    /// leaves it to the first.
    owned: bool,
}

impl SetupQueue {
    // Cost: O(1).
    pub(crate) fn open(emitter_id: u64) -> Self {
        let mut owned = false;
        if let Ok(mut map) = queues().lock() {
            map.entry(emitter_id).or_insert_with(|| {
                owned = true;
                VecDeque::new()
            });
        }
        Self { emitter_id, owned }
    }

    /// The oldest event, or `None` once there is none: the queue is closed
    /// then, in one step, so a later event runs by itself.
    // Cost: O(1).
    fn next_or_close(&mut self) -> Option<SetupEvent> {
        if !self.owned {
            return None;
        }
        let mut map = queues().lock().ok()?;
        let event = map.get_mut(&self.emitter_id).and_then(VecDeque::pop_front);
        if event.is_none() {
            map.remove(&self.emitter_id);
            self.owned = false;
        }
        event
    }
}

impl Drop for SetupQueue {
    fn drop(&mut self) {
        if self.owned
            && let Ok(mut map) = queues().lock()
        {
            map.remove(&self.emitter_id);
        }
    }
}

/// `callback` of a `whenever` nested in the block of `emitter_id`, made to
/// queue its calls while the block's sources are being opened. Returned as it
/// is when they are not.
// Cost: O(1).
pub(crate) fn queued_while_opening(emitter_id: Option<u64>, kind: SetupEventKind, callback: Value) -> Value {
    let Some(emitter_id) = emitter_id else {
        return callback;
    };
    if !queues().lock().is_ok_and(|map| map.contains_key(&emitter_id)) {
        return callback;
    }
    setup_event_block(emitter_id, kind, callback)
}

impl Interpreter {
    /// `__mutsu_setup_event($emitter-id, $kind, &callback, |args)`: the body of
    /// a [`queued_while_opening`] callback. Queues the call, or makes it when
    /// the block's sources are open by now.
    // Cost: O(1), plus the callback's own cost when it is called.
    pub(in crate::runtime) fn run_setup_event(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let [emitter_id, kind, callback, args @ ..] = args else {
            return Err(RuntimeError::new("__mutsu_setup_event takes an emitter, a kind and a callback"));
        };
        let emitter_id = emitter_id.as_int().unwrap_or_default() as u64;
        let event = SetupEvent::Call {
            kind: match kind.as_int() {
                Some(1) => SetupEventKind::Done,
                Some(2) => SetupEventKind::Quit,
                _ => SetupEventKind::Emit,
            },
            callback: callback.clone(),
            args: args.to_vec(),
        };
        {
            let mut map = queues().lock().map_err(|_| RuntimeError::new("a supply's event queue is poisoned"))?;
            if let Some(queue) = map.get_mut(&emitter_id) {
                queue.push_back(event);
                return Ok(Value::NIL);
            }
        }
        self.call_setup_event(emitter_id, event)?;
        Ok(Value::NIL)
    }

    // Cost: the callback's own.
    fn call_setup_event(&mut self, emitter_id: u64, event: SetupEvent) -> Result<(), RuntimeError> {
        match event {
            SetupEvent::Call {
                kind: SetupEventKind::Emit | SetupEventKind::Quit,
                callback,
                args,
            } => self.call_supply_tap(callback, args).map(|_| ()),
            SetupEvent::Call {
                kind: SetupEventKind::Done,
                callback,
                ..
            } => self.invoke_done_callback_or_quit(callback, emitter_id).map(|_| ()),
            SetupEvent::SourceQuit { supplier_id, reason } => self.propagate_late_quit(supplier_id, reason),
        }
    }

    /// Run `handler`, a handler of the block of `emitter_id`, and then what
    /// arrived for the block's `whenever`s in the meantime. A caller whose
    /// event may come from inside another handler of the block asks
    /// [`wait_for_running_handler`] first.
    // Cost: O(1) plus the handler's own cost and that of the e waiting events.
    pub(in crate::runtime) fn run_block_handler<T>(
        &mut self,
        emitter_id: Option<u64>,
        handler: impl FnOnce(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        let Some(emitter_id) = emitter_id.filter(|id| !runs_handler_of(*id)) else {
            return handler(self);
        };
        let mut queue = SetupQueue::open(emitter_id);
        let done_before = supplier_done_call_count(emitter_id);
        let running = RunningHandler::enter(emitter_id);
        let result = handler(self);
        drop(running);
        // `next` and `last` end the body, not the block.
        if result.as_ref().is_err_and(|err| !(err.is_next() || err.is_last())) {
            return result;
        }
        while !block_has_ended(emitter_id, done_before)
            && let Some(event) = queue.next_or_close()
        {
            self.call_setup_event(emitter_id, event)?;
        }
        result
    }

    /// Run the events of `queue` until it is empty or the block has ended, and
    /// close it. Returns what the bodies emitted.
    // Cost: O(e) plus the callbacks' own cost, e = events.
    pub(in crate::runtime) fn run_setup_queue(&mut self, mut queue: SetupQueue) -> Result<Vec<Value>, RuntimeError> {
        let emitter_id = queue.emitter_id;
        let done_before = supplier_done_call_count(emitter_id);
        let mut emitted = Vec::new();
        while let Some(event) = queue.next_or_close() {
            self.async_state.supply_emit_buffer.push(EmitFrame::capture());
            let result = self.call_setup_event(emitter_id, event);
            if let Some(frame) = self.async_state.supply_emit_buffer.pop() {
                emitted.extend(frame.values);
            }
            result?;
            if block_has_ended(emitter_id, done_before) {
                break;
            }
        }
        Ok(emitted)
    }
}

/// Has the block of `emitter_id` run `done` since its count was `done_before`,
/// or been closed, or quit?
// Cost: O(1).
fn block_has_ended(emitter_id: u64, done_before: u64) -> bool {
    supplier_done_call_count(emitter_id) > done_before
        || supplier_block_is_closed(emitter_id)
        || supplier_status(emitter_id).2.is_some()
}
