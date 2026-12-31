use super::*;
use crate::value::ValueView;

/// This process's id, for the `%*ENV`-less fallback in `syscall(0)`. wasm32 has
/// no process to ask, and reports 0.
#[cfg(not(target_arch = "wasm32"))]
fn current_pid() -> i64 {
    std::process::id() as i64
}

#[cfg(target_arch = "wasm32")]
fn current_pid() -> i64 {
    0
}

impl Interpreter {
    pub(super) fn builtin_kill(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let signal = args.first().map(super::to_int).unwrap_or(15);
        let mut success = true;
        let mut had_pid = false;
        for val in args.iter().skip(1) {
            had_pid = true;
            let pid = super::to_int(val);
            success &= crate::runtime::system_introspect::send_signal(pid, signal);
        }
        if !had_pid {
            success = false;
        }
        Ok(Value::truth(success))
    }

    pub(super) fn builtin_syscall(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let Some(val) = args.first() else {
            return Ok(Value::NIL);
        };
        let num = super::to_int(val);
        if num == 0 {
            let pid = self
                .env
                .get("*PID")
                .and_then(|v| v.deref_container().as_int())
                .unwrap_or_else(current_pid);
            return Ok(Value::int(pid));
        }
        Ok(Value::int(-1))
    }

    /// The seconds `sleep` and `sleep-timer` are asked for: a type object is 0
    /// with a warning, an object is asked for its number.
    // Cost: O(1), plus the object's `Numeric`.
    fn sleep_seconds(&mut self, seconds: &Value) -> Result<Value, RuntimeError> {
        Self::unhandled_failure_error(seconds)?;
        let seconds = seconds.deref_container();
        if seconds.is_nil() || seconds.is_package_value() {
            return self.warn_uninitialized_numeric_operand(seconds, 0);
        }
        if crate::runtime::to_float_value(&seconds).is_some() {
            return Ok(seconds);
        }
        self.require_instance_number(&seconds, "Numeric")?;
        self.require_instance_number(&seconds, "Real")?;
        self.coerce_numeric_bridge_value(seconds)
    }

    pub(super) fn builtin_sleep(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let secs = match args.first() {
            Some(seconds) => {
                let seconds = self.sleep_seconds(seconds)?;
                // Text that is no number does not sleep.
                let seconds = crate::runtime::to_float_value(&seconds).unwrap_or(0.0);
                Some(if seconds.is_nan() { 0.0 } else { seconds })
            }
            None => None,
        };
        match secs {
            None | Some(f64::INFINITY) => {
                // sleep with no args or Inf sleeps indefinitely.
                // Poll for global exit flag so that `start { exit }` can
                // wake us up.
                loop {
                    sleep_quiescent(Duration::from_millis(100));
                    if let Some(code) = super::builtins_control_flow::global_exit_requested() {
                        self.control.halted = true;
                        self.control.exit_code = code;
                        return Ok(Value::NIL);
                    }
                }
            }
            Some(s) => {
                let duration = crate::runtime::system_introspect::duration_from_seconds(Some(s));
                // For large sleep durations, poll periodically so that
                // a global exit() from another thread can interrupt us.
                if duration > Duration::from_secs(10) {
                    interruptible_sleep(duration);
                    if let Some(code) = super::builtins_control_flow::global_exit_requested() {
                        self.control.halted = true;
                        self.control.exit_code = code;
                        return Ok(Value::NIL);
                    }
                } else {
                    sleep_quiescent(duration);
                }
                self.sync_shared_vars_to_env();
                Ok(Value::NIL)
            }
        }
    }



    pub(super) fn builtin_sleep_timer(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let args: Vec<Value> = match args.first() {
            Some(seconds) => {
                let seconds = self.sleep_seconds(seconds)?;
                Self::unhandled_failure_error(&seconds)?;
                vec![seconds]
            }
            None => Vec::new(),
        };
        let duration = crate::runtime::system_introspect::duration_from_seconds(crate::runtime::system_introspect::seconds_from_value(args.first().cloned()));
        let start = crate::thread_compat::mono_now();
        crate::gc::block_quiescent(|| crate::thread_compat::sleep(duration));
        let elapsed = crate::thread_compat::mono_now() - start;
        let remaining = (duration.as_secs_f64() - elapsed).max(0.0);
        Ok(crate::builtins::arith::make_duration_value(remaining))
    }

    pub(super) fn builtin_sleep_until(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let arg = args.first().cloned();
        // Extract the target POSIX timestamp, handling Instant (TAI) values
        let target_posix = match &arg {
            Some(v) => match v.view() {
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } if class_name.as_str() == "Instant" => {
                    // Instant stores TAI time; convert back to POSIX
                    attributes
                        .as_map()
                        .get("value")
                        .and_then(super::to_float_value)
                        .map(crate::builtins::methods_0arg::temporal::instant_to_posix)
                }
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } if class_name.as_str() == "DateTime" => {
                    // Compute posix from DateTime attributes
                    use crate::builtins::methods_0arg::temporal::{
                        datetime_attrs, datetime_to_posix,
                    };
                    Some(datetime_to_posix(&datetime_attrs(&(attributes).as_map())))
                }
                _ => crate::runtime::system_introspect::seconds_from_value(arg.clone()),
            },
            None => crate::runtime::system_introspect::seconds_from_value(arg),
        };
        if let Some(target) = target_posix {
            let now = crate::value::current_time_secs_f64();
            if target <= now {
                return Ok(Value::FALSE);
            }
            let diff_secs = target - now;
            crate::gc::block_quiescent(|| {
                crate::thread_compat::sleep(Duration::from_secs_f64(diff_secs))
            });
            return Ok(Value::TRUE);
        }
        Ok(Value::FALSE)
    }

    /// `start { ... }` — spawn a thread to execute the block and return a Promise.
    pub(crate) fn builtin_start(&mut self, args: Vec<Value>) -> Result<Value, RuntimeError> {
        let block = args.into_iter().next().unwrap_or(Value::NIL);
        // Under a user `$*SCHEDULER` the body is cued through it (ADR-0105 D1).
        let scheduler = self
            .user_scheduler()
            .or_else(|| self.current_thread_scheduler());
        self.start_callable_promise(block, crate::sym!("Promise"), scheduler, None)
    }

    /// Build the `RuntimeError` for a broken Promise observed by `await`.
    ///
    /// Rakudo rethrows the cause `but X::Await::Died`: a bare reason
    /// (`$p.break("s")`) first becomes an `X::AdHoc`, then the role is
    /// composed into it, so `.^name` is `X::AdHoc+{X::Await::Died}` (or
    /// `MyEx+{X::Await::Died}`, `X::AdHoc+{X::Promise::Broken}+{X::Await::Died}`
    /// for a cause that already crossed a `.result`), while `.message` and the
    /// type checks stay the cause's. The role's `await-backtrace` records the
    /// await site; its `gist` ("An operation first awaited: ... Died with the
    /// exception: ...") lives in `wrapper_role_gist`. The cause's own
    /// backtrace is left as the throw location, as in rakudo.
    pub(super) fn await_died_error(&mut self, cause: Value) -> RuntimeError {
        let cause = self.broken_promise_cause(cause);
        let ex = self.stamp_throw_site_backtrace(cause);
        let message = crate::runtime::promise_errors::exception_instance_of(&ex)
            .and_then(|inst| match inst.view() {
                ValueView::Instance { attributes, .. } => attributes
                    .as_map()
                    .get("message")
                    .map(Value::to_string_value),
                _ => None,
            })
            .unwrap_or_else(|| ex.to_string_value());
        use crate::runtime::wrapper_role_gist::{AWAIT_BACKTRACE_ATTR, AWAIT_DIED_ROLE};
        let mixed = match self.mix_wrapper_role(ex.clone(), AWAIT_DIED_ROLE, AWAIT_BACKTRACE_ATTR) {
            Ok(mixed) => mixed,
            Err(_) => {
                let mut err = RuntimeError::new(message);
                err.exception = Some(Box::new(ex));
                return err;
            }
        };
        // An uncaught one reports its gist, as rakudo's top-level handler does.
        let text = match self.wrapper_role_gist(&mixed) {
            Some(Ok(g)) => g.to_string_value(),
            _ => message,
        };
        let mut err = RuntimeError::new(text);
        err.exception = Some(Box::new(mixed));
        err
    }

    /// Normalize a single `await` target. A `Supply` is awaited via its
    /// `.Promise` (kept with the last emitted value when the supply completes,
    /// broken if it quits) — `await $supply` ≡ `await $supply.Promise`. Other
    /// `Awaitable` objects hand back the native Promise/Channel handle from
    /// `get-await-handle`; native Promise and Channel values remain leaves for
    /// the specialized wait/receive paths below.
    fn await_normalize(&mut self, v: Value) -> Result<Value, RuntimeError> {
        // A type object has nothing to wait for: the caller refuses it.
        if matches!(v.view(), ValueView::Package(_)) {
            return Ok(v);
        }
        if let ValueView::Instance { class_name, .. } = v.view()
            && crate::value::supply_class::is_supply_class(class_name)
        {
            // The arguments of the `await` are not those of the calls that tap
            // the supply.
            return self.without_pending_call_arg_sources(|this| {
                if class_name == crate::sym!("Supply")
                    && let ValueView::Instance { attributes, .. } = v.view()
                {
                    let supply = attributes.to_map();
                    return this.native_supply(&supply, "Promise", vec![Value::TRUE]);
                }
                this.call_method_with_values(v, "Promise", vec![])
            });
        }
        let native_await_target = matches!(v.view(), ValueView::Promise(_) | ValueView::Channel(_))
            || matches!(
                v.view(),
                ValueView::Instance { class_name, .. } if class_name == crate::sym!("Promise")
            );
        if !native_await_target && self.type_matches_value("Awaitable", &v) {
            let handle = self.call_method_with_values(v, "get-await-handle", vec![])?;
            return self.await_handle_to_promise(handle);
        }
        self.await_handle_to_promise(v)
    }

    /// An `Awaitable::Handle` (ADR-15519) is awaited through a Promise built
    /// by the prelude's `MUTSU_AWAIT::handle-promise`: an already-settled
    /// handle keeps or breaks it at once, a pending one through
    /// `subscribe-awaiter`. Anything else is returned unchanged.
    // TODO: the prelude routine is reached through `call_function`, like the
    // DEPARSE entry; a native handle adapter for Promise/Channel would avoid
    // that hop.
    fn await_handle_to_promise(&mut self, v: Value) -> Result<Value, RuntimeError> {
        let is_handle = matches!(v.view(), ValueView::Instance { .. })
            && self.type_matches_value("Awaitable::Handle", &v);
        if is_handle {
            return self.call_function("MUTSU_AWAIT::handle-promise", vec![v]);
        }
        Ok(v)
    }

    /// What `await` dies with when it is handed something that is not a
    /// defined `Awaitable`; `alone` when it was the only thing awaited.
    // Cost: O(1).
    pub(super) fn await_refusal(&mut self, value: &Value, alone: bool) -> RuntimeError {
        let type_name = crate::value::types::what_type_name(value);
        let message = if (alone && !crate::runtime::types::value_is_defined(value))
            || self.type_matches_value("Awaitable", value)
        {
            format!("Must specify a defined Awaitable to await (got an undefined {type_name})")
        } else {
            format!("Can only specify Awaitable objects to await (got a {type_name})")
        };
        let mut attrs = HashMap::new();
        attrs.insert("message".to_string(), Value::str(message));
        self.await_died_error(Value::make_instance(crate::sym!("X::AdHoc"), attrs))
    }

    /// Recursively descend through arbitrarily-nested list structure, collecting
    /// each leaf as a normalized await target. `await` must wait on *every*
    /// Promise no matter how deeply it is nested inside list literals — the old
    /// code only descended two list levels, so promises nested deeper (e.g.
    /// `await (((p(), (p(), (p(),))), ...), ...)`) were pushed as raw values and
    /// never `.wait()`ed, intermittently returning before their side effects
    /// landed (S17-promise/nonblocking-await.t test 28). A Promise/Channel is a
    /// leaf even if some list helper could peek inside it, so it is never
    /// descended.
    fn await_collect_targets(
        &mut self,
        v: Value,
        out: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        // An argument read from a variable may arrive wrapped in a transient
        // `VarRef` or a `ContainerRef` (a captured module-scope lexical); the
        // Promise/Channel underneath is the await target.
        let v = if v.is_varref() {
            v.unwrap_varref().deref_container()
        } else {
            v.deref_container()
        };
        if !matches!(v.view(), ValueView::Promise(_) | ValueView::Channel(_))
            && let Some(items) = v.as_list_items()
        {
            let items: Vec<Value> = items.to_vec();
            for it in items {
                self.await_collect_targets(it, out)?;
            }
            return Ok(());
        }
        out.push(self.await_normalize(v)?);
        Ok(())
    }

    pub(super) fn builtin_await(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.is_empty() {
            return Err(RuntimeError::new(
                "Must specify an Awaitable to await (got an empty list)",
            ));
        }
        // An awaiter the program bound is asked, as rakudo's `await` asks
        // `$*AWAITER`; the built-in ones wait natively, below.
        let user_awaiter = self.user_awaiter();
        // ADR-17790: the `start` body's own `await` parks instead of blocking.
        if let Some(armed) = self.async_state.task_park.armed.take()
            && user_awaiter.is_none()
            && armed.call_depth == self.call_frames.len()
            && let Some(on) = self.threads.await_park_target(args)
        {
            let park = &mut self.async_state.task_park;
            park.parked_on = Some(on);
            park.parked_stack = Some(armed.stack);
            park.parked_frame_base = armed.frame_base;
            return Err(RuntimeError::new(
                crate::runtime::start_task::AWAIT_PARK_SIGNAL,
            ));
        }
        if let Some(awaiter) = user_awaiter {
            return self.await_through_awaiter(awaiter, args);
        }
        // A `react` that an awaiter of the program's own passed on: this
        // thread runs it, as it does without such an awaiter.
        if let Some(block) = self.awaited_react_block(args) {
            return self
                .run_react_block(block, None)
                .map(|()| Value::NIL)
                .map_err(|e| self.died_in_awaiter(e));
        }
        // ADR-0058: `await (^10).map({ start { … } })` hands us a Seq whose
        // callback has not run yet — the Promises only exist once it does.
        self.reify_map_grep_seq_args(args)?;
        // `await $p` answers what the one Awaitable was kept with, a Slip
        // included; `await @p` answers a List, of however many there are.
        let one_awaitable = matches!(args, [arg] if {
            let arg = arg.unwrap_varref().deref_container();
            matches!(arg.view(), ValueView::Promise(_) | ValueView::Channel(_))
                || arg.as_list_items().is_none()
        });
        let mut await_targets: Vec<Value> = Vec::new();
        for arg in args {
            self.await_collect_targets(arg.clone(), &mut await_targets)?;
        }
        let mut results = Vec::new();
        for arg in &await_targets {
            match arg.view() {
                ValueView::Promise(shared) => {
                    let bare = shared.awaits_bare_result();
                    let (result, output, stderr) = shared.wait();
                    self.io.emit_output(&output);
                    self.io.output_sink_mut().stderr_output.push_str(&stderr);
                    if shared.status() == "Broken" {
                        self.sync_shared_vars_to_env();
                        // Raku wraps the broken Promise's cause in X::Await::Died.
                        return Err(self.await_died_error(result));
                    }
                    // Replay deferred Proc::Async taps — the promise's own Proc
                    // result, or those of a settled component of an
                    // allof/anyof composite.
                    self.replay_settled_proc_taps(&shared, &result);
                    let result = if bare {
                        result.deitemize_element()
                    } else {
                        result
                    };
                    results.push(result);
                    // Sync shared variables after each thread completes
                    self.sync_shared_vars_to_env();
                }
                // `await $channel` blocks for the next value (like `.receive`):
                // returns it, or throws X::Channel::ReceiveOnClosed when the
                // channel is drained and closed, or the failure cause when failed.
                ValueView::Channel(ch) => match ch.receive_result() {
                    Ok(None) => return Err(crate::runtime::methods_promise::channel_receive_closed_error()),
                    Ok(Some(value)) => results.push(value),
                    Err(cause) => {
                        let ex = crate::runtime::promise_errors::promise_cause_value(cause);
                        let mut err = RuntimeError::new(ex.to_string_value());
                        err.exception = Some(Box::new(ex));
                        return Err(err);
                    }
                },
                _ => return Err(self.await_refusal(arg, args.len() == 1 && await_targets.len() == 1)),
            }
        }
        // Sync shared variables back from child threads
        self.sync_shared_vars_to_env();

        // Process any pending instance destroys (e.g. objects that were nilled
        // before the start block but whose DESTROY wasn't yet triggered).
        self.run_pending_instance_destroys()?;

        // Drain shared thread output buffers (concurrent output interleaved in real order).
        self.io.drain_shared_thread_output();

        if one_awaitable && results.len() == 1 {
            return Ok(results.swap_remove(0));
        }

        // Slip results flatten into the surrounding await result list (slip
        // semantics): `await start { (2, 3).Slip }, start { 4 }` yields
        // `(2, 3, 4)`, not `((2, 3), 4)`. A plain List/Array result is NOT a
        // Slip and stays nested, matching Raku.
        if results
            .iter()
            .any(|r| matches!(r.view(), ValueView::Slip(_)))
        {
            let mut flat = Vec::with_capacity(results.len());
            for r in results {
                if let ValueView::Slip(items) = r.view() {
                    flat.extend(items.iter().cloned());
                } else {
                    flat.push(r);
                }
            }
            results = flat;
        }

        Ok(Value::array(results))
    }


    /// `signal(SIGINT, ...)` — returns a Supply that emits Signal enum values
    /// when the process receives the specified OS signals.
    pub(super) fn builtin_signal(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        // Keep the arguments that name a signal, in their original form: they
        // are both what the Supply emits and the spec a later re-tap re-arms
        // from (see `rearm_signal_supply`).
        let signals: Vec<Value> = args
            .iter()
            .filter(|v| signal_number(v).is_some())
            .cloned()
            .collect();

        let supply_id = super::native_methods::next_supply_id();
        // A refused signal reader thread is a catchable X::AdHoc (#9401).
        if let Err(e) = arm_signal_supply(supply_id, &signals) {
            super::native_methods::discard_supply_channel(supply_id);
            return Err(crate::runtime::builtins_system::refused_thread_error(e));
        }

        let mut attrs = std::collections::HashMap::new();
        attrs.insert("values".to_string(), Value::array(Vec::new()));
        attrs.insert("taps".to_string(), Value::array(Vec::new()));
        attrs.insert("supply_id".to_string(), Value::int(supply_id as i64));
        attrs.insert("signal_numbers".to_string(), Value::array(signals));
        Ok(Value::make_instance(crate::sym!("Supply"), attrs))
    }
}

/// Sleep `duration`, counted GC-quiescent. On the main program's thread
/// the sleep ends early when a worker's `exit` is waiting to be adopted
/// (ADR-11617); the VM sees the pending exit right after the `sleep` op.
// Cost: O(1) plus the sleep.
fn sleep_quiescent(duration: Duration) {
    crate::gc::block_quiescent(|| {
        #[cfg(not(target_arch = "wasm32"))]
        crate::exit_handover::sleep_interruptible(duration);
        #[cfg(target_arch = "wasm32")]
        crate::thread_compat::sleep(duration);
    });
}

/// Sleep for the given duration, but check for global exit every 100ms.
fn interruptible_sleep(total: Duration) {
    let start = crate::thread_compat::mono_now();
    let total_secs = total.as_secs_f64();
    while crate::thread_compat::mono_now() - start < total_secs {
        let remaining = total_secs - (crate::thread_compat::mono_now() - start);
        let chunk = Duration::from_secs_f64(remaining).min(Duration::from_millis(100));
        sleep_quiescent(chunk);
        if super::builtins_control_flow::global_exit_requested().is_some() {
            return;
        }
    }
}

/// The signal number an argument of `signal()` names, if it names one: a
/// `Signal` enum value (`SIGTERM`) or a bare number.
fn signal_number(value: &Value) -> Option<i64> {
    match value.view() {
        ValueView::Enum { value, .. } => Some(value.as_i64()),
        ValueView::Int(i) => Some(i),
        _ => None,
    }
}

/// Give `supply_id` a fresh event channel and register it with the signal
/// watcher for each of `signals`.
///
/// Run at `signal()` time and again whenever the supply is tapped after the
/// watcher retired it (`rearm_signal_supply`), which is how rakudo behaves:
/// its signal Supply arms the handler while a tap is in force and disarms it
/// when the last one goes.
///
/// Fails only when the OS refuses the process-wide signal reader thread on its
/// first use (#9401).
fn arm_signal_supply(supply_id: u64, signals: &[Value]) -> std::io::Result<()> {
    let (tx, rx) = super::native_methods::supply_channel::supply_event_channel();

    // Register the channel in the supply channel map
    if let Ok(mut map) = super::native_methods::supply_channel_map_pub().lock() {
        map.insert(supply_id, rx);
    }

    // Set up real signal handling using pipe + sigaction
    for sig_val in signals {
        if let Some(signum) = signal_number(sig_val) {
            signal_watcher::register_signal(signum as i32, supply_id, tx.clone(), sig_val.clone())?;
        }
    }
    Ok(())
}

/// Re-arm a `signal()` Supply that is being tapped again after the watcher
/// retired its registrations (every earlier tap gone, or `Tap.close`).
///
/// Called from the tap paths before they claim the supply's channel. Without
/// it, re-tapping a signal Supply held in a variable would deliver nothing —
/// rakudo delivers to the new tap, having re-armed the handler for it.
/// A no-op for every other Supply, and for a signal Supply that is still
/// armed.
pub(crate) fn rearm_signal_supply(attrs: &crate::value::AttrMap) {
    let Some(ValueView::Array(signals, ..)) = attrs.get("signal_numbers").map(Value::view) else {
        return;
    };
    let Some(ValueView::Int(supply_id)) = attrs.get("supply_id").map(Value::view) else {
        return;
    };
    let supply_id = supply_id as u64;
    if super::native_methods::has_supply_channel(supply_id) {
        return;
    }
    // Re-arming only ever follows a `signal()` call that succeeded, and that
    // call started the reader thread, so this cannot hit a refused spawn.
    let _ = arm_signal_supply(supply_id, &signals.to_vec());
}

impl crate::runtime::thread_sharing::ThreadSharing {
    /// The promise an `await` of `args` parks on (ADR-17790): the first
    /// unresolved one, when every argument is a Promise or a list of them.
    /// `None` -- block, as always -- when one is anything else (a lazy Seq
    /// would be reified, a Channel received from), when all are resolved, or
    /// while the task holds a `Lock`: the lock is the thread's, and a parked
    /// task may resume on another one.
    ///
    /// A promise of a user scheduler blocks too. The task that scheduler was
    /// cued with has to wait until the awaiter blocks again (ADR-0105 D3). A
    /// blocking awaiter subscribes to its next promise before it gives that turn
    /// back; a parking one unwinds its frames first, and the scheduler could
    /// resolve the promise meanwhile.
    // Cost: O(a), a = the arguments and the items of list arguments.
    fn await_park_target(&self, args: &[Value]) -> Option<crate::value::SharedPromise> {
        if self.in_critical_section() {
            return None;
        }
        let mut target = None;
        let mut note = |v: &Value| -> bool {
            let v = v.unwrap_varref().deref_container();
            match v.view() {
                ValueView::Promise(shared) => {
                    if shared.is_resolved() {
                        return true;
                    }
                    if target.is_none() {
                        target = Some(shared.clone());
                    }
                    shared.scheduler().is_none()
                }
                _ => false,
            }
        };
        for arg in args {
            let arg = arg.unwrap_varref().deref_container();
            match arg.view() {
                ValueView::Promise(_) => {
                    if !note(&arg) {
                        return None;
                    }
                }
                ValueView::Array(items, ..) => {
                    if !items.iter().all(&mut note) {
                        return None;
                    }
                }
                _ => return None,
            }
        }
        target
    }
}
