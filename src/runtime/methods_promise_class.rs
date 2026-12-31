use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// `Promise.start(&code, :&catch, :$scheduler)`: a promise kept with the block's
    /// result, run on the scheduler.
    pub(crate) fn promise_class_start(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let cls = self.types.promise_class_name(target)?;
        // The block is the first positional, wherever the named argument sits.
        let block = args
            .iter()
            .find(|a| !matches!(a.view(), ValueView::Pair(..)))
            .cloned()
            .unwrap_or(Value::NIL);
        if let Err(e) = self.bind_callable_param("&code", &block) {
            return Some(Err(e));
        }
        let scheduler = self.promise_scheduler_binding(crate::runtime::call_helpers::named_value(args, "scheduler"));
        let catch = crate::runtime::call_helpers::named_value(args, "catch");
        if let Some(catch) = &catch
            && let Err(e) = self.bind_callable_param("&catch", catch)
        {
            return Some(Err(e));
        }
        // What follows the block is for the block.
        let rest: Vec<Value> = args
            .iter()
            .filter(|a| !matches!(a.view(), ValueView::Pair(..)))
            .skip(1)
            .cloned()
            .collect();
        let block = if rest.is_empty() {
            block
        } else {
            match self.call_method_with_values(block, "assuming", rest) {
                Ok(block) => block,
                Err(e) => return Some(Err(e)),
            }
        };
        Some(self.start_callable_promise(block, Symbol::intern(&cls), scheduler, catch))
    }


    /// Hand `promise` to a user `$*SCHEDULER` via `.cue(&keeper, :$in)`, where
    /// `&keeper` is a synthesized zero-arg block whose body is
    /// `$vow.keep(True)`. Returns the scheduler's cancellation value, which
    /// the caller discards (`Promise.in` returns the promise itself).
    fn cue_promise_on_scheduler(
        &mut self,
        scheduler: Value,
        promise: &SharedPromise,
        delay_key: &str,
        delay: Value,
    ) -> Result<Value, RuntimeError> {
        let keeper = promise_keeper_block(promise);
        let named = Value::pair(delay_key.to_string(), delay);
        self.call_method_with_values(scheduler, "cue", vec![keeper, named])
    }


    /// Promise.in dispatch
    pub(crate) fn dispatch_promise_in(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(cls) = self.types.promise_class_name(target) {
            // The delay is handed to a custom scheduler's `cue(:in)` as given
            // (an Int stays an Int, as in Rakudo): coercing it to a Num would
            // make `Instant + $delay` on a virtual clock pick up f64 noise.
            let delay_arg = args
                .iter()
                .find(|a| !matches!(a.view(), ValueView::Pair(..)))
                .cloned();
            let secs = match delay_arg.as_ref().map_or(Ok(0.0), seconds_of) {
                Ok(secs) => secs,
                Err(e) => return Some(Err(e)),
            };
            let promise =
                self.new_bound_promise(Symbol::intern(&cls), crate::runtime::call_helpers::named_value(args, "scheduler"));
            // mutsu resolves this promise itself (the timer keeps it), so it
            // is vowed: user `.keep`/`.break`/`.vow` on it is X::Promise::Vowed.
            promise.mark_vowed();
            let ret = Value::promise(promise.clone());
            if let Some(scheduler) = promise.scheduler() {
                if let Err(e) = self.cue_promise_on_scheduler(
                    scheduler,
                    &promise,
                    "in",
                    delay_arg.unwrap_or_else(|| Value::num(secs)),
                ) {
                    return Some(Err(e));
                }
                return Some(Ok(ret));
            }
            if let Err(e) = keep_promise_after(promise, secs) {
                return Some(Err(e));
            }
            return Some(Ok(ret));
        }
        None
    }

    /// Promise.at dispatch
    pub(crate) fn dispatch_promise_at(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(cls) = self.types.promise_class_name(target) {
            // at_time may be an Instant (TAI) or a plain numeric (POSIX).
            // Convert Instant values to POSIX for delay calculation.
            let at_time = match args
                .iter()
                .find(|a| !matches!(a.view(), ValueView::Pair(..)))
                .map(|v| (v, v.view()))
            {
                Some((
                    _,
                    ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    },
                )) if class_name == crate::sym!("Instant") => {
                    let tai = attributes
                        .as_map()
                        .get("value")
                        .map(|v| v.to_f64())
                        .unwrap_or(0.0);
                    crate::builtins::methods_0arg::temporal::instant_to_posix(tai)
                }
                Some((v, _)) => match seconds_of(v) {
                    Ok(secs) => secs,
                    Err(e) => return Some(Err(e)),
                },
                None => 0.0,
            };
            let now = crate::value::current_time_secs_f64();
            let delay = at_time - now;
            let promise =
                self.new_bound_promise(Symbol::intern(&cls), crate::runtime::call_helpers::named_value(args, "scheduler"));
            promise.mark_vowed();
            let ret = Value::promise(promise.clone());
            if let Some(scheduler) = promise.scheduler() {
                // Rakudo's `Promise.at` cues with `:in($at - now)`, not `:at`,
                // so a virtual-time scheduler measures the delay from its own
                // clock. Match that.
                if let Err(e) = self.cue_promise_on_scheduler(scheduler, &promise, "in", Value::num(delay))
                {
                    return Some(Err(e));
                }
                return Some(Ok(ret));
            }
            if let Err(e) = keep_promise_after(promise, delay) {
                return Some(Err(e));
            }
            return Some(Ok(ret));
        }
        None
    }

    /// Promise.kept dispatch
    pub(crate) fn dispatch_promise_kept(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(cls) = self.types.promise_class_name(target) {
            let value = args.first().cloned().unwrap_or(Value::TRUE);
            let promise = self.new_bound_promise(Symbol::intern(&cls), None);
            promise.keep(value, String::new(), String::new());
            return Some(Ok(Value::promise(promise)));
        }
        None
    }

    /// Promise.broken dispatch
    pub(crate) fn dispatch_promise_broken(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(cls) = self.types.promise_class_name(target) {
            let reason_val = args
                .first()
                .cloned()
                .unwrap_or_else(|| Value::str_from("Died"));
            // Whoever awaits the promise takes the text of the reason.
            if let Err(error) = self.reify_for_pure_text(&reason_val) {
                return Some(Err(error));
            }
            let promise = self.new_bound_promise(Symbol::intern(&cls), None);
            promise.break_with(reason_val, String::new(), String::new());
            return Some(Ok(Value::promise(promise)));
        }
        None
    }

    /// Promise.allof dispatch
    pub(crate) fn dispatch_promise_allof(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(cls) = self.types.promise_class_name(target) {
            let promise = self.new_bound_promise(Symbol::intern(&cls), None);
            promise.mark_vowed();
            let ret = Value::promise(promise.clone());
            let promises = match self.collect_promise_combinator_inputs("allof", args) {
                Ok(p) => p,
                Err(e) => return Some(Err(e)),
            };
            super::native_methods::register_promise_combinator_sources(
                &promise,
                super::native_methods::PromiseCombinator::Allof,
                promises.clone(),
            );
            if promises.is_empty() {
                promise.keep(Value::TRUE, String::new(), String::new());
                return Some(Ok(ret));
            }
            // Registered spawn: `p.wait()` clones arbitrary result `Value`s
            // and the thread drops its promise handles at exit (the waits
            // themselves are already STW-aware / quiescent).
            // A refused thread is a catchable X::AdHoc (ADR-0123).
            let spawned = crate::runtime::builtins_system::try_spawn_gc_helper_thread(
                "promise-comb",
                move || {
                    for p in &promises {
                        p.wait();
                    }
                    promise.keep(Value::TRUE, String::new(), String::new());
                },
            );
            if let Err(e) = spawned {
                return Some(Err(
                    crate::runtime::builtins_system::SpawnError::Os(e).to_runtime_error()
                ));
            }
            return Some(Ok(ret));
        }
        None
    }

    /// Promise.anyof dispatch
    pub(crate) fn dispatch_promise_anyof(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(cls) = self.types.promise_class_name(target) {
            let promise = self.new_bound_promise(Symbol::intern(&cls), None);
            promise.mark_vowed();
            let ret = Value::promise(promise.clone());
            let promises = match self.collect_promise_combinator_inputs("anyof", args) {
                Ok(p) => p,
                Err(e) => return Some(Err(e)),
            };
            if promises.is_empty() {
                promise.keep(Value::TRUE, String::new(), String::new());
                return Some(Ok(ret));
            }
            // Record the sources so that awaiting the composite can still replay
            // the deferred `Proc::Async` taps of whichever source has settled —
            // an `anyof` result is a plain `True`, so the `Proc`-result hook in
            // `await` would otherwise never fire.
            super::native_methods::register_promise_combinator_sources(
                &promise,
                super::native_methods::PromiseCombinator::Anyof,
                promises.clone(),
            );
            // Resolve on the first input to settle, via each input's
            // `on_resolve` waiter queue — no polling thread. `try_keep` makes
            // the first resolver win and later ones no-ops.
            for p in &promises {
                let anyof = promise.clone();
                let _ = p.on_resolve(Box::new(move |_, _, _, _| {
                    let _ = anyof.try_keep(Value::TRUE);
                }));
            }
            return Some(Ok(ret));
        }
        None
    }
}

/// The number of seconds `value` gives `Promise.in` or `Promise.at`: a string
/// has to be a number, and `NaN` is no time.
// Cost: O(n), n = length of a string.
fn seconds_of(value: &Value) -> Result<f64, RuntimeError> {
    let bare = value.deref_container();
    if let ValueView::Str(text) = bare.descalarize().view()
        && crate::runtime::str_numeric::parse_raku_str_to_numeric(&text).is_none()
    {
        return Err(crate::builtins::methods_0arg::str_numeric_error(&text));
    }
    let secs = value.to_f64();
    if secs.is_nan() {
        return Err(super::native_methods::cue_nan_error());
    }
    Ok(secs)
}

/// Keep `promise` with True once `secs` have elapsed, via the shared
/// deadline-heap timer — no per-timer OS thread. `keep` never runs user
/// code on the resolver (waiters dispatch to their own thread), so it is
/// safe on the timer driver. `+Inf` means the promise never resolves.
/// A refused timer driver thread is a catchable X::AdHoc, as for
/// `Promise.allof` (ADR-0123, #9401).
fn keep_promise_after(promise: SharedPromise, secs: f64) -> Result<(), RuntimeError> {
    if secs == f64::INFINITY {
        return Ok(());
    }
    super::native_methods::interval_timer::register_once(
        super::native_methods::interval_timer::clamp_delay_secs(secs),
        Box::new(move || {
            promise.keep(Value::TRUE, String::new(), String::new());
        }),
    )
    .map_err(crate::runtime::builtins_system::refused_thread_error)
}

/// A zero-arg block that keeps `promise` with `True`, as a first-class
/// `Callable` a user scheduler can store and invoke later.
///
/// It keeps through the promise's **vow**, not through `$promise.keep`:
/// `Promise.in`/`.at` hand the runtime the right to resolve the promise
/// (`mark_vowed`), so the user-facing `.keep` on it is X::Promise::Vowed
/// by design. Rakudo's own cued closure closes over the vow the same way.
fn promise_keeper_block(promise: &SharedPromise) -> Value {
    crate::runtime::methods_promise_scheduler::vow_method_thunk(promise, "keep", Value::TRUE)
}
