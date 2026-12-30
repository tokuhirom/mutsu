use super::*;

impl std::fmt::Debug for PromiseState {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("PromiseState")
            .field("status", &self.status)
            .field("result", &self.result)
            .field("output", &self.output)
            .field("stderr_output", &self.stderr_output)
            .field("class_name", &self.class_name)
            .finish()
    }
}

/// A sunk `start` promise that broke with nobody to observe it: the
/// exception, the worker thread id, and the output the worker left buffered.
/// Rakudo's scheduler treats it as fatal: it prints the diagnostic and exits
/// the program with status 1 (#9767).
pub struct UnhandledBreak {
    pub result: Value,
    pub thread_id: i64,
    pub output: String,
    pub stderr_output: String,
}

impl PromiseState {
    /// The fatal-report decision, taken under the promise's own lock so it
    /// fires exactly once whichever of "sunk" and "broken" happens last.
    fn take_unhandled_break(&mut self) -> Option<UnhandledBreak> {
        let (result, thread_id) = self.take_unhandled_report()?;
        Some(UnhandledBreak {
            result,
            thread_id,
            output: std::mem::take(&mut self.output),
            stderr_output: std::mem::take(&mut self.stderr_output),
        })
    }

    fn take_unhandled_report(&mut self) -> Option<(Value, i64)> {
        if !self.report_unhandled
            || self.status != "Broken"
            || self.observed
            || self.unhandled_reported
        {
            return None;
        }
        self.unhandled_reported = true;
        Some((self.result.clone(), self.thread_id))
    }
}

/// Rakudo's report for an exception nobody handled in scheduled code: the
/// header line, the message and (when there is one) the backtrace.
// Cost: O(m), m = the message and backtrace length.
pub fn unhandled_promise_text(result: &Value, thread_id: i64) -> String {
    let (message, backtrace) = match result.view() {
        ValueView::Instance { attributes, .. } => {
            let attrs = attributes.as_map();
            let message = attrs
                .get("message")
                .map(Value::to_string_value)
                .unwrap_or_else(|| result.to_string_value());
            let backtrace = attrs.get("backtrace").map(Value::to_string_value);
            (message, backtrace)
        }
        _ => (result.to_string_value(), None),
    };
    let mut text = format!(
        "Unhandled exception in code scheduled on thread {}\n{}\n",
        thread_id, message
    );
    if let Some(backtrace) = backtrace
        && !backtrace.is_empty()
    {
        text.push_str(&backtrace);
        text.push('\n');
    }
    text
}

impl Default for SharedPromise {
    // Cost: O(1).
    fn default() -> Self {
        Self::new()
    }
}

impl SharedPromise {
    /// This promise's never-reused `.WHICH` id. It replaces the inner
    /// allocation's ADDRESS, which is unique only among live objects:
    /// `Promise.new.WHICH eq Promise.new.WHICH` was `True` whenever the second
    /// temporary landed on the first one's freed block.
    pub fn which_id(&self) -> u64 {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().which_id.get()
    }

    pub fn new() -> Self {
        Self::new_with_class(crate::sym!("Promise"))
    }

    pub fn new_with_class(class_name: Symbol) -> Self {
        Self {
            inner: crate::gc::Gc::new((
                Mutex::new(PromiseState {
                    which_id: crate::value::which_id::WhichId::default(),
                    status: "Planned".to_string(),
                    result: Value::Nil,
                    output: String::new(),
                    stderr_output: String::new(),
                    class_name,
                    waiters: Vec::new(),
                    wake_next: 0,
                    wake_granted: 0,
                    wake_resumed: 0,
                    wake_rendezvous: false,
                    keeper: None,
                    keeper_yielded: false,
                    vow_taken: false,
                    report_unhandled: false,
                    observed: false,
                    unhandled_reported: false,
                    thread_id: 0,
                    scheduler: None,
                    dynamic_scope: None,
                    bare_result: false,
                }),
                Condvar::new(),
            )),
        }
    }

    pub fn new_kept(result: Value) -> Self {
        Self {
            inner: crate::gc::Gc::new((
                Mutex::new(PromiseState {
                    which_id: crate::value::which_id::WhichId::default(),
                    status: "Kept".to_string(),
                    result,
                    output: String::new(),
                    stderr_output: String::new(),
                    class_name: crate::sym!("Promise"),
                    waiters: Vec::new(),
                    wake_next: 0,
                    wake_granted: 0,
                    wake_resumed: 0,
                    wake_rendezvous: false,
                    keeper: None,
                    keeper_yielded: false,
                    vow_taken: false,
                    report_unhandled: false,
                    observed: false,
                    unhandled_reported: false,
                    thread_id: 0,
                    scheduler: None,
                    dynamic_scope: None,
                    bare_result: false,
                }),
                Condvar::new(),
            )),
        }
    }

    /// Consume this promise's single vow. Returns `false` when a vow was
    /// already taken (by `.vow`, `.keep` or `.break`), which is what
    /// `X::Promise::Vowed` reports. Internal resolution paths (`keep`,
    /// `break_with`, `try_keep`, `try_break`) deliberately do NOT consult
    /// the flag: they stand in for the `Vow` object mutsu itself holds.
    pub fn take_vow(&self) -> bool {
        let (lock, _) = &*self.inner;
        let mut state = lock.lock().unwrap();
        if state.vow_taken {
            return false;
        }
        state.vow_taken = true;
        true
    }

    /// Mark this promise as internally vowed: mutsu owns its resolution, so
    /// user code must not `.keep`/`.break`/`.vow` it. Rakudo does this for
    /// every promise it resolves itself (`Promise.start`, `.in`, `.at`,
    /// `.allof`, `.anyof`, `.then`, ...) — but NOT for `Promise.kept` /
    /// `Promise.broken`, which hand back an already-settled promise whose
    /// vow was never taken.
    pub fn mark_vowed(&self) {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().vow_taken = true;
    }

    /// Mark a sunk `start` promise: a Broken result nobody observes is fatal.
    /// When the worker already broke it, the break is returned here for the
    /// sinking thread to report; otherwise the worker reports it when it breaks
    /// ([`Self::take_unhandled_break`]).
    // Cost: O(1).
    pub fn mark_unhandled(&self) -> Option<UnhandledBreak> {
        let (lock, _) = &*self.inner;
        let mut state = lock.lock().unwrap();
        state.report_unhandled = true;
        state.take_unhandled_break()
    }

    /// Called by the worker right after it broke this promise: the break, when
    /// the promise was already sunk and nobody observed it (#9767).
    // Cost: O(1).
    pub fn take_unhandled_break(&self) -> Option<UnhandledBreak> {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().take_unhandled_break()
    }

    /// Mark the promise as observed by user code. This suppresses the
    /// destruction-time diagnostic; `await`/`.result` still rethrow Broken
    /// promises through their normal paths.
    pub fn mark_observed(&self) {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().observed = true;
    }

    pub fn set_thread_id(&self, thread_id: i64) {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().thread_id = thread_id;
    }

    /// Bind this promise to a user scheduler (ADR-0105 D1); `None` means a
    /// built-in one. See `PromiseState::scheduler`.
    pub fn set_scheduler(&self, scheduler: Option<Value>) {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().scheduler = scheduler;
    }

    /// An `await` that finds this promise kept hands its result out without a
    /// container (`PromiseState::bare_result`).
    // Cost: O(1).
    pub fn await_without_container(&self) {
        let (lock, _) = &*self.inner;
        lock.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .bare_result = true;
    }

    /// Whether an `await` starting now takes the result out of its container.
    // Cost: O(1).
    pub fn awaits_bare_result(&self) -> bool {
        let (lock, _) = &*self.inner;
        let state = lock
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        state.bare_result && state.status == "Kept"
    }

    /// The user scheduler this promise is bound to, if any.
    pub fn scheduler(&self) -> Option<Value> {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().scheduler.clone()
    }

    /// Give this promise the dynamic variables of `PromiseState::dynamic_scope`.
    // Cost: O(1).
    pub fn set_dynamic_scope(&self, scope: Value) {
        let (lock, _) = &*self.inner;
        let mut state = lock.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
        state.dynamic_scope = Some(scope);
    }

    /// The dynamic variables this promise was given, if any.
    // Cost: O(1).
    pub fn dynamic_scope(&self) -> Option<Value> {
        let (lock, _) = &*self.inner;
        let state = lock.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
        state.dynamic_scope.clone()
    }

    pub fn class_name(&self) -> Symbol {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().class_name
    }

    pub fn id(&self) -> usize {
        crate::gc::Gc::as_ptr(&self.inner) as usize
    }

    pub fn result_blocking(&self) -> Value {
        self.wait().0
    }
}

impl PartialEq for SharedPromise {
    fn eq(&self, other: &Self) -> bool {
        crate::gc::Gc::ptr_eq(&self.inner, &other.inner)
    }
}

impl Default for SharedChannel {
    // Cost: O(1).
    fn default() -> Self {
        Self::new()
    }
}

impl SharedChannel {
    /// This channel's never-reused `.WHICH` id — see the `SharedPromise` twin.
    pub fn which_id(&self) -> u64 {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().which_id.get()
    }

    pub fn new() -> Self {
        let closed_promise = SharedPromise::new();
        Self {
            inner: crate::gc::Gc::new((
                Mutex::new(ChannelState {
                    which_id: crate::value::which_id::WhichId::default(),
                    queue: std::collections::VecDeque::new(),
                    send_closed: false,
                    drained_closed: false,
                    failure: None,
                    closed_promise,
                    taps: Vec::new(),
                    next_tap_id: 1,
                    wakers: Vec::new(),
                }),
                Condvar::new(),
            )),
        }
    }

    pub fn send(&self, value: Value) {
        let (lock, cvar) = &*self.inner;
        let mut state = lock.lock().unwrap();
        if state.send_closed {
            return;
        }
        state.queue.push_back(value);
        cvar.notify_one();
        for w in &state.wakers {
            w.notify();
        }
    }

    pub(super) fn finish_if_drained(state: &mut ChannelState) {
        if state.send_closed && state.queue.is_empty() && !state.drained_closed {
            state.drained_closed = true;
            if let Some(err) = state.failure.clone() {
                let _ = state.closed_promise.try_break(err);
            } else {
                let _ = state.closed_promise.try_keep(Value::Nil);
            }
        }
    }

    /// The next queued value, blocking until one arrives. `Ok(None)` once the
    /// channel is closed and drained (or the waiting thread is interrupted),
    /// so a sent `Nil` is an element like any other value.
    pub fn receive_result(&self) -> Result<Option<Value>, Value> {
        // GC safepoint (§9.2a `await`): the blocking-receive entry, before the
        // channel lock is taken — see `SharedPromise::wait`.
        crate::scheduler_host::poll_await();
        let (lock, cvar) = &*self.inner;
        loop {
            // STW-aware: block (quiescent) until there is something to take or
            // the channel is drained-closed; the queue pop / `Value` clones run
            // only outside a stop-the-world window. On wasm the wait pumps the
            // cooperative scheduler, so a queued `start` block gets to send.
            // See `SharedPromise::wait` for the worker-`exit` interruption
            // (ADR-11617).
            let mut state = match crate::gc::wait_until(lock, cvar, |s| {
                !s.queue.is_empty()
                    || s.drained_closed
                    || crate::exit_handover::interrupts_current_thread()
            }) {
                Some(state) if state.queue.is_empty() && !state.drained_closed => {
                    return Ok(None);
                }
                Some(state) => state,
                None => return Err(Value::str(crate::gc::DEADLOCK_MESSAGE.to_string())),
            };
            if let Some(val) = state.queue.pop_front() {
                Self::finish_if_drained(&mut state);
                return Ok(Some(val));
            }
            if state.drained_closed {
                if let Some(err) = state.failure.clone() {
                    return Err(err);
                }
                return Ok(None);
            }
        }
    }

    /// Put `value` at the head of the queue, so the next receive takes it
    /// (`nqp::unshift` on a `ConcBlockingQueue`). Ignored on a closed channel,
    /// as `send` is.
    // Cost: O(1) (one lock and a wakeup).
    pub fn unshift(&self, value: Value) {
        let (lock, cvar) = &*self.inner;
        let mut state = lock.lock().unwrap();
        if state.send_closed {
            return;
        }
        state.queue.push_front(value);
        cvar.notify_one();
        for w in &state.wakers {
            w.notify();
        }
    }

    /// The `index`th waiting value, left in the queue (`nqp::atpos` on a
    /// `ConcBlockingQueue`); `None` past the end.
    // Cost: O(1).
    pub fn peek(&self, index: usize) -> Option<Value> {
        let (lock, _) = &*self.inner;
        lock.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .queue
            .get(index)
            .cloned()
    }

    /// Whether no value is waiting to be received.
    // Cost: O(1).
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// The values waiting to be received.
    // Cost: O(1).
    pub fn len(&self) -> usize {
        let (lock, _) = &*self.inner;
        lock.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .queue
            .len()
    }

    pub fn poll_result(&self) -> Result<Option<Value>, Value> {
        let (lock, _) = &*self.inner;
        let mut state = lock.lock().unwrap();
        if let Some(val) = state.queue.pop_front() {
            Self::finish_if_drained(&mut state);
            return Ok(Some(val));
        }
        if state.drained_closed
            && let Some(err) = state.failure.clone()
        {
            return Err(err);
        }
        Ok(None)
    }

    pub fn close(&self) {
        let (lock, cvar) = &*self.inner;
        let mut state = lock.lock().unwrap();
        state.send_closed = true;
        Self::finish_if_drained(&mut state);
        cvar.notify_all();
        for w in &state.wakers {
            w.notify();
        }
    }

    pub fn fail(&self, error: Value) {
        let (lock, cvar) = &*self.inner;
        let mut state = lock.lock().unwrap();
        state.send_closed = true;
        state.failure = Some(error);
        Self::finish_if_drained(&mut state);
        cvar.notify_all();
        for w in &state.wakers {
            w.notify();
        }
    }

    pub fn closed_promise(&self) -> SharedPromise {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().closed_promise.clone()
    }

    pub fn can_send(&self) -> bool {
        let (lock, _) = &*self.inner;
        !lock.lock().unwrap().send_closed
    }

    /// True once the channel is closed *and* every queued value has been
    /// drained. Unlike `can_send()` (which flips the instant `close()` runs,
    /// even with values still queued), this is set atomically inside the lock
    /// only when the queue empties on a closed channel. A poller that marks a
    /// subscription done on `!can_send()` would drop a value enqueued in the
    /// TOCTOU window between a `poll_result()` (seen empty) and the close check;
    /// gating on this flag instead keeps polling until the value is delivered.
    pub fn is_drained_closed(&self) -> bool {
        let (lock, _) = &*self.inner;
        lock.lock().unwrap().drained_closed
    }

    /// Register a drive-loop waker to poke on future send/close/fail (no-op
    /// if this exact waker is already registered).
    pub fn register_waker(&self, waker: &crate::value::waker::ReactWaker) {
        let (lock, _) = &*self.inner;
        let mut state = lock.lock().unwrap();
        if !state.wakers.iter().any(|w| w.id() == waker.id()) {
            state.wakers.push(waker.clone());
        }
    }

    pub fn unregister_waker(&self, waker_id: usize) {
        let (lock, _) = &*self.inner;
        let mut state = lock.lock().unwrap();
        state.wakers.retain(|w| w.id() != waker_id);
    }
}

impl PartialEq for SharedChannel {
    fn eq(&self, other: &Self) -> bool {
        crate::gc::Gc::ptr_eq(&self.inner, &other.inner)
    }
}
