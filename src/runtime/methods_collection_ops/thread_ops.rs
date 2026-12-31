//! `Thread` construction, starting (`Thread.start` / `Thread.run`) and
//! joining (`Thread.finish` / `Thread.join`). Split out of `socket_thread`
//! to keep both files under the 500-line limit.

use super::*;
use crate::value::AttrMap;
use crate::value::ValueView;

impl Interpreter {
    /// Thread.start({ block }) -- spawn a real OS thread
    /// Supports named params: :name("..."), :app_lifetime
    pub(crate) fn dispatch_thread_start(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Extract the block and named parameters from args
        let mut block = Value::NIL;
        let mut thread_name = "<anon>".to_string();
        let mut app_lifetime = false;

        for arg in args {
            match arg.view() {
                ValueView::Pair(k, v) if k.as_str() == "name" => {
                    thread_name = v.to_string_value();
                }
                ValueView::Pair(k, v) if k.as_str() == "app_lifetime" => {
                    app_lifetime = v.truthy();
                }
                _ => {
                    block = arg.clone();
                }
            }
        }

        self.bind_callable_param("&code", &block)?;
        let thread_id = super::next_thread_id();
        super::claim_thread_start(thread_id);

        let mut attrs = HashMap::new();
        attrs.insert("id".to_string(), Value::int(thread_id as i64));
        attrs.insert("name".to_string(), Value::str(thread_name));
        attrs.insert("app_lifetime".to_string(), Value::truth(app_lifetime));
        let thread = Value::make_instance(crate::sym!("Thread"), attrs);
        self.spawn_thread_body(block, thread.clone(), thread_id, app_lifetime)?;
        Ok(thread)
    }

    /// A `Thread` that is created but not started (`Thread.new`,
    /// `nqp::newthread`); `.run` / `nqp::threadrun` starts it. The id is
    /// allocated here: rakudo reports a real `.id` on a not-yet-started thread.
    // Cost: O(1).
    pub(in crate::runtime) fn new_thread_object(
        class_name: Symbol,
        code: Value,
        name: String,
        app_lifetime: bool,
    ) -> Value {
        let mut attrs = HashMap::new();
        // `Thread.new(code => $c)` names the variable's container.
        attrs.insert("code".to_string(), code.deref_container());
        attrs.insert("id".to_string(), Value::int(super::next_thread_id() as i64));
        attrs.insert("name".to_string(), Value::str(name));
        attrs.insert("app_lifetime".to_string(), Value::truth(app_lifetime));
        Value::make_instance(class_name, attrs)
    }

    /// `Thread.run` — start a `Thread.new`-constructed (not yet started)
    /// thread, returning the invocant (rakudo: `method run(Thread:D:)` returns
    /// `self`).
    ///
    /// Rakudo documents "it is an error to run a thread that has already been
    /// started", and MoarVM enforces that with a VM-level panic; mutsu raises
    /// an ordinary catchable exception instead.
    pub(in crate::runtime) fn dispatch_thread_run(
        &mut self,
        target: &Value,
        attributes: &AttrMap,
    ) -> Result<Value, RuntimeError> {
        let thread_id = attributes
            .get("id")
            .or_else(|| attributes.get("thread_id"))
            .and_then(|v| v.as_int())
            .ok_or_else(|| RuntimeError::new("Thread.run: this Thread has no thread id"))?
            as u64;
        let block = attributes.get("code").cloned().ok_or_else(|| {
            RuntimeError::new("Thread.run: this Thread was created without any code to run")
        })?;
        let app_lifetime = attributes
            .get("app_lifetime")
            .map(|v| v.truthy())
            .unwrap_or(false);
        if !super::claim_thread_start(thread_id) {
            return Err(RuntimeError::new(
                "Thread.run: cannot run a thread that has already been started",
            ));
        }
        self.spawn_thread_body(block, target.clone(), thread_id, app_lifetime)?;
        Ok(target.clone())
    }

    /// Spawn the OS thread that runs `block` with `thread` as its `$*THREAD`,
    /// registering its join handle under
    /// `thread_id` unless the thread is `app_lifetime` (those are killed when
    /// the process's main thread terminates, so nothing ever joins them).
    ///
    /// A thread the OS refuses (even at the smallest stack tier, ADR-0123) is
    /// a catchable `X::AdHoc`, not a panic.
    fn spawn_thread_body(
        &mut self,
        block: Value,
        thread: Value,
        thread_id: u64,
        app_lifetime: bool,
    ) -> Result<(), RuntimeError> {
        // Immediate stdout so the thread's output lands in real chronological
        // order relative to the main thread's direct writes.
        let mut thread_interp = self.fork_for_new_dynamic_scope();
        thread_interp.io.set_immediate_stdout(true);
        let mutsu_tid = thread_id as i64;
        // Use the large user-code stack (matches `start {}` / Promise / Supply
        // worker threads): `Thread.start` runs arbitrary user code, and the
        // default ~2-8 MiB thread stack overflows on deep VM nesting (e.g. an
        // async server whose react loop constructs objects whose BUILD re-enters
        // the VM -- HTTP::Server::Tiny). See `stack_budget::initial_stack_bytes`.
        // Deliberately NOT pooled (ADR-0020 §3.6): a `Thread.start` thread has
        // user-visible identity (`$*THREAD.id`) stable for its whole lifetime.
        use crate::runtime::builtins_system::{StackPolicy, try_spawn_user_thread};
        // Join the threads that finished since the last start, so a program
        // that never calls `.finish` does not keep every finished thread's
        // stack (#18667).
        super::reap_finished_threads(false);
        // The registry stays locked from the spawn to the insert: the reaper
        // takes a queued id with no handle for one `.finish` already joined,
        // so the handle must be in place before the thread can queue its id.
        // An app_lifetime thread is not waited for at exit (it is killed when
        // the main thread exits), but `.finish` still joins it, so its handle
        // is kept apart from the ones `join_outstanding_threads` drains.
        let registry = if app_lifetime {
            &super::APP_LIFETIME_THREAD_HANDLES
        } else {
            &THREAD_HANDLES
        };
        let mut handles = registry
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let handle = try_spawn_user_thread("raku-thread", StackPolicy::Required, move || {
            // Set the mutsu thread ID for $*THREAD.id consistency
            super::set_current_mutsu_thread_id(mutsu_tid);
            // `$*THREAD` inside the thread is the very object `Thread.start`
            // / `Thread.new` handed out, so a mixin on either side is shared.
            super::set_current_thread_object(thread);
            match thread_interp.call_sub_value(block, vec![]) {
                Ok(_) => {}
                // Nothing takes the exception of a bare thread: the program
                // ends with it, as with one of its mainline.
                Err(e) => {
                    let report = thread_interp
                        .render_uncaught(&e)
                        .unwrap_or_else(|| e.message.to_string());
                    thread_interp.emit_stderr(&format!("{}\n", report.trim_end_matches('\n')));
                    let _ = thread_interp.builtin_exit(&[Value::int(1)]);
                }
            }
            // Flush any remaining buffered output from the thread
            let output = std::mem::take(&mut thread_interp.io.output_sink_mut().output);
            if !output.is_empty() {
                // wasm has no readable process stdout, so leftovers go to the
                // shared buffer `Thread.finish` drains (see `OutputSink::emit`).
                #[cfg(target_arch = "wasm32")]
                if let Some(shared) = thread_interp.io.output_sink().shared_thread_output.clone() {
                    shared.lock().unwrap().push_str(&output);
                }
                #[cfg(not(target_arch = "wasm32"))]
                {
                    use std::io::Write;
                    let _ = std::io::stdout().write_all(output.as_bytes());
                    let _ = std::io::stdout().flush();
                }
            }
            let stderr = std::mem::take(&mut thread_interp.io.output_sink_mut().stderr_output);
            if !stderr.is_empty() {
                use std::io::Write;
                let _ = std::io::stderr().write_all(stderr.as_bytes());
                let _ = std::io::stderr().flush();
            }
            super::thread_reap::note_thread_body_finished(thread_id);
        })
        .map_err(|e| e.to_runtime_error())?;
        handles.insert(thread_id, handle);
        Ok(())
    }

    /// Thread.finish -- join the thread (block until it completes)
    pub(crate) fn dispatch_thread_finish(
        &mut self,
        attributes: &AttrMap,
    ) -> Result<Value, RuntimeError> {
        let thread_id = attributes
            .get("id")
            .or_else(|| attributes.get("thread_id"))
            .and_then(|v| {
                if let ValueView::Int(i) = v.view() {
                    Some(i as u64)
                } else {
                    None
                }
            })
            .ok_or_else(|| RuntimeError::new("Thread has no thread_id"))?;
        // One made by `Thread.new` holds its code until `.run`; the initial
        // thread and the workers of a pool have none.
        if attributes.contains_key("code") && !super::thread_was_started(thread_id) {
            return Err(RuntimeError::new("Could not join thread: no such process"));
        }

        let handle = THREAD_HANDLES
            .lock()
            .unwrap()
            .remove(&thread_id)
            .or_else(|| {
                super::APP_LIFETIME_THREAD_HANDLES
                    .lock()
                    .ok()
                    .and_then(|mut handles| handles.remove(&thread_id))
            });
        if handle.is_none()
            && let Some(panicked) = super::thread_reap::take_reaped(thread_id)
        {
            // Already joined by the reaper (#18667): answer as the join would.
            if panicked {
                return Err(RuntimeError::new("Thread panicked"));
            }
            crate::runtime::thread_usage::note_thread_joined();
        }
        if let Some(handle) = handle {
            // STW-aware: a thread blocked in `.finish`/join counts as quiescent
            // for the GC's cooperative stop-the-world (it cannot mutate the Gc
            // graph until the join returns).
            match crate::gc::block_quiescent(|| join_unless_exit_pending(handle)) {
                Ok(joined) => {
                    joined.map_err(|_| RuntimeError::new("Thread panicked"))?;
                    crate::runtime::thread_usage::note_thread_joined();
                }
                // A worker's `exit` is waiting for this (the main program's)
                // thread to adopt it, and the joined thread may be that very
                // worker (ADR-11617, #13052). Keep its handle and unwind.
                Err(handle) => {
                    THREAD_HANDLES.lock().unwrap().insert(thread_id, handle);
                    return Err(RuntimeError::exit_handover_pending());
                }
            }
        }
        // Sync shared variables back to env after thread completes
        self.sync_shared_vars_to_env();
        // Joining a thread is a synchronization point: flush any output the
        // thread buffered into `shared_thread_output` (e.g. TAP lines from a
        // thread spawned inside a subtest, which cannot use immediate stdout —
        // see `dispatch_thread_start`) so it lands in real chronological order
        // now, rather than at some later, possibly out-of-order sync point.
        self.io.drain_shared_thread_output();
        Ok(Value::TRUE)
    }
}

/// Join `handle`, or hand it back when this is the main program's thread and a
/// worker's `exit` is waiting to be adopted (ADR-11617, #13052). A join cannot
/// be woken, so the adopter thread polls `is_finished` instead, starting at
/// 50 µs and doubling up to `exit_handover::POLL`, so a short-lived thread is
/// joined about as promptly as by a blocking join. Every other thread joins as
/// before.
// Cost: O(1) plus the wait; the adopter wakes O(log(POLL / 50 µs)) times, then
// once per POLL.
fn join_unless_exit_pending<T>(
    handle: crate::thread_compat::JoinHandle<T>,
) -> Result<std::thread::Result<T>, crate::thread_compat::JoinHandle<T>> {
    // The browser build has no worker threads, so no `exit` to wait for.
    #[cfg(not(target_arch = "wasm32"))]
    if crate::exit_handover::is_adopter_thread() {
        let mut pause = std::time::Duration::from_micros(50);
        loop {
            if handle.is_finished() {
                return Ok(handle.join());
            }
            if crate::exit_handover::requested() {
                return Err(handle);
            }
            std::thread::park_timeout(pause);
            pause = (pause * 2).min(crate::exit_handover::POLL);
        }
    }
    Ok(handle.join())
}
