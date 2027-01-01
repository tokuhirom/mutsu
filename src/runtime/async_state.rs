//! The `async` subsystem of ADR-10779: the interpreter's in-flight state for
//! `gather`/`take`, lazy pulls, `supply`/`react`/`whenever` and the
//! emit buffers between them.

use super::*;

/// What a running `gather` (or a loop used as an expression) has collected.
pub(crate) struct GatherCollector {
    pub(crate) items: Vec<Value>,
    /// How many items the pull that runs the body wants; `None` for all.
    pub(crate) limit: Option<usize>,
    /// The sequence of a loop used as an expression: only
    /// `OpCode::TakeLoopValue` adds to it, a `take` passes it by.
    pub(crate) loop_values: bool,
    /// How many CONTROL handlers were active when the pull began: those are
    /// further out than the gather, and see none of its takes.
    pub(crate) handlers: usize,
    /// The puller reads each item as it gets it: a `Proxy` taken is FETCHed
    /// at its `take` (`PullOut::reads_values`).
    pub(crate) reads_values: bool,
    /// The frame that runs the body.
    pub(crate) puller: GatherPuller,
}

/// The activation that pulls a gather, set aside while the body runs in the
/// gather's own env. No call frame records it, and an exception handler it
/// installed runs in it ([`crate::runtime::Interpreter::gather_puller_of`]).
pub(crate) struct GatherPuller {
    pub(crate) env: crate::env::Env,
    /// Its upvalues, when the pull set them aside itself.
    pub(crate) upvalues: Option<Vec<Option<Value>>>,
    /// Its base on the shared slot stack.
    pub(crate) base: usize,
    /// How many call frames there were, at which level of nested runs: each
    /// level counts its own.
    pub(crate) depth: usize,
    pub(crate) level: usize,
    /// How many CATCH handlers were active when the pull began.
    pub(crate) catch_handlers: usize,
}

impl GatherCollector {
    // Cost: O(1).
    pub(crate) fn limit_reached(&self) -> bool {
        self.limit.is_some_and(|limit| self.items.len() >= limit)
    }
}

#[derive(Default)]
pub(crate) struct AsyncState {
    pub(crate) gathers: Vec<GatherCollector>,
    /// The next gather opened is pulled by a consumer that reads values.
    pub(crate) next_gather_reads_values: bool,
    pub(crate) supply_emit_buffer: Vec<EmitFrame>,
    /// `whenever` subscription markers registered while a react drive loop is
    /// already running (a `whenever` nested inside another `whenever`'s body).
    /// The loop adopts them on its next round; see
    /// `Interpreter::adopt_newly_registered_subscriptions`.
    pub(crate) pending_react_subscriptions: Vec<Value>,
    /// Cold `supply { }` bodies a react-mode `whenever` already ran at
    /// `whenever` time (rakudo taps the source there), keyed by the
    /// `whenever` id; the drive loop's `build_react_subscriptions` adopts the
    /// result instead of running the body a second time.
    pub(crate) prerun_on_demand: HashMap<u64, PreRunOnDemand>,
    /// Emitter `Supplier`s of the `supply` blocks whose code is currently on the
    /// stack, innermost last. `emit` is caught by the innermost *dynamically*
    /// enclosing supply, so a `sub` that is not lexically inside the block still
    /// emits into it when called from within — the parser's `supply` rewrite
    /// (`emit x` -> `$__mutsu_supply_emitter_N.emit(x)`) only reaches `emit`
    /// written directly in the body, and a nested sub's closure never captured
    /// the emitter. Pushed around a `whenever` body invoked as a live-supplier
    /// tap, where the emitter is recovered from the callback's captured env.
    /// A running `react` block stands on it as Nil: it has no emitter to emit
    /// to or to end, and hides those around it.
    pub(crate) active_supply_emitters: Vec<Value>,
    /// A derived supply stage released its source tap while it was handed a
    /// value; the stream delivering that value stops (`supply_tap_stream`).
    pub(crate) stage_stopped: bool,
    /// `whenever <Promise>` sources inside a `supply` block, rewritten to a
    /// stand-in supplier and waiting to be armed. A supplier keeps no backlog,
    /// so the promise must not be armed until the consumer has registered the
    /// taps for the rewritten subscription — see
    /// `Interpreter::normalize_promise_whenever_markers`.
    pub(crate) pending_promise_whenever_arms: Vec<(crate::value::SharedPromise, Value)>,
    pub(crate) supply_emit_timed_buffer: Vec<Vec<(Value, crate::thread_compat::Instant)>>,
    /// Active streaming consumers for on-demand `supply { ... }` bodies driven by
    /// `react`. When a stream consumer is registered for an emitter's
    /// `supplier_id`, `emit` delivers the value to the consumer callback
    /// synchronously (instead of buffering into `supply_emit_buffer`), so an
    /// infinite synchronous body (`supply { loop { emit(...) } }`) can be
    /// terminated by the consumer's `done` on emit-to-dead-consumer.
    pub(crate) supply_stream_consumers: Vec<crate::runtime::react_whenever::StreamConsumer>,
    /// The supply block whose `whenever` died of a value streamed to it, for
    /// the error that is on its way out (`RuntimeError::from_downstream_tap`).
    pub(crate) failed_consumer_block: Option<u64>,
    /// Nesting depth of the running `react` drive loop. `> 0` while the event
    /// loop is polling subscriptions and dispatching `whenever`/`LAST`/`QUIT`
    /// callbacks. Used so a `whenever` that taps an on-demand supply from inside
    /// a running react (`whenever $outer { whenever $sod { } }`) routes the
    /// supply's `closing => { ... }` callbacks to the main react thread instead
    /// of firing them on an async body's worker thread (where a write to a
    /// captured react-block lexical would be lost).
    pub(crate) react_active: usize,
    /// A `whenever` is tapping an `IO::Socket::Async.listen` supply, whose
    /// connections the block's own loop then handles.
    pub(crate) listening_whenever: bool,
    /// Async on-demand supplies tapped by a nested `whenever` while a react drive
    /// loop is running: `(done_signal_promise, closing_callbacks)`. The drive
    /// loop fires each entry's `closing` callbacks on the main thread once the
    /// promise resolves (the emitter signalled `done`), so per-tap
    /// `closing => { ... }` runs on the react thread rather than a worker thread.
    pub(crate) pending_tap_closes: Vec<(crate::value::SharedPromise, Vec<Value>)>,
    /// The waker of the innermost running react/await drive loop on this
    /// thread, so sources wired up mid-loop (a nested `whenever` tapping an
    /// async on-demand supply -> `pending_tap_closes`) can wake the loop when
    /// they become ready instead of waiting out its idle cap.
    pub(crate) current_react_waker: Option<crate::value::waker::ReactWaker>,
    pub(crate) gather_for_loop_resume: Option<crate::value::ForLoopResumeState>,
    /// The routine tables of the suspended regions of the frame that is being
    /// parked or resumed (`vm::vm_region_registry`).
    pub(crate) suspended_registries: Vec<crate::value::SuspendedRegistry>,
    /// The same for the dynamic variables of suspended loop bodies
    /// (`vm::vm_loop_scope_suspend`).
    pub(crate) suspended_loop_scopes: Vec<crate::value::SuspendedLoopScope>,
    /// The dynamic variables that the `gather` body being pulled declares
    /// itself; `None` outside a bounded pull.
    pub(crate) gather_body_dynamics: Option<crate::vm::GatherBodyDynamics>,
    /// Transient hand-off from a consumed `ForLoopResumeState` to its loop
    /// executor: the mid-body ip the resumed iteration's first body run
    /// starts at (see `ForLoopResumeState::resume_body_ip`).
    pub(crate) gather_resume_body_ip: Option<usize>,
    /// The same hand-off for the record's `body_stack`: pushed by the loop or
    /// `try` region just before its resumed body continues (#19830).
    pub(crate) gather_resume_body_stack: Vec<Value>,
    /// The same hand-off for the names a suspended bare block had declared.
    pub(crate) gather_resume_declared: Vec<crate::symbol::Symbol>,
    /// The same hand-off for the bindings a suspended `do` block's exit took
    /// back.
    pub(crate) gather_resume_kept: crate::value::KeptBindings,
    /// The same hand-off for a list record's `collected`: the values a
    /// collecting `for` gathered before it suspended (#21727).
    pub(crate) gather_resume_collected: Option<Vec<Value>>,
    /// The value a `take` reached by a call (`10 + take $i`) returns, kept
    /// when that take suspends a lazy pull: the resumed expression continues
    /// with it on the stack (#19830).
    pub(crate) gather_take_return: Option<Value>,
    /// Set by `take_value` when a lazy pull's take limit is reached inside a
    /// condition-driven loop (`while`/`until`/C-style `loop`): the suspension
    /// is DEFERRED to that loop's next iteration boundary, where re-entering
    /// from the condition on resume is exact. Suspending at the `take` itself
    /// replayed the statements between the take and the iteration end
    /// (`while $n > 1 { take $n; $n div= 2 }` yielded 6,6,6... —
    /// 99problems-31-to-40.t P37).
    pub(crate) gather_suspend_pending: bool,
    /// A handler that ran at its throw site has resumed it with
    /// `gather_suspend_pending` set: the call it resumed is where to suspend.
    pub(crate) gather_resumed_in_place: bool,
    /// True while the innermost enclosing loop op is condition-driven
    /// (`while`/`until`/C-style/`repeat`), i.e. a take-limit hit should defer
    /// to its iteration boundary (`gather_suspend_pending`). `for` loops keep
    /// the immediate at-take signal: their positional resume state
    /// (`next_index`) makes the at-take suspension exact for element values,
    /// and roast pins its side-effect timing (S04-statements/gather.t
    /// "gather is lazy"). Saved/restored on loop-op entry/exit.
    pub(crate) lazy_take_boundary_defer: bool,
    /// True while an opcode that `take`s once per element of its own internal
    /// loop (a hyper method call, `@a».take`) is executing in the current
    /// frame. A take-limit hit then parks `gather_suspend_pending` instead of
    /// signalling, and the op suspends after it completes — see
    /// `vm/vm_take_deferring_op.rs` (#9785). Saved/cleared around each lazy
    /// pull so a nested pull's own takes still suspend at the take.
    pub(crate) take_defer_to_op_end: bool,
    /// The innermost deferral of `take_defer_to_op_end` is a phaser's or a
    /// handler's, whose own code may loop forever: past an overshoot of the
    /// limit its `take` signals after all.
    pub(crate) take_defer_bounded: bool,
    /// Call-frame depth (`call_frames.len()`) at entry to the innermost active
    /// lazy-gather pull (`force_lazy_list_vm_n_inner`), `None` outside one.
    /// The pull driver can only snapshot/resume ITS OWN frame (ip, stack,
    /// locals of the gather body's compiled code), so a take-limit hit inside
    /// a NESTED routine call cannot suspend soundly: the signal would unwind
    /// the callee frames and leave the saved ip pointing at the caller's
    /// call op with its arguments already drained (resume then skips the call
    /// or underflows the stack — `gather trip(5)` with `take` inside `trip`'s
    /// `for` loop). `take_value` compares the live depth against this and,
    /// when the take is deeper, parks `gather_suspend_pending` instead of
    /// raising: the pull keeps collecting until a condition-driven loop in
    /// the driver's OWN frame reaches its next iteration boundary, which
    /// happens only after the callee has returned and is a sound suspension
    /// point. `gather_suspend_boundary_reached` compares against this field
    /// again so a loop *inside* the callee leaves the flag alone. The pull may
    /// over-produce but always stops; before the flag was parked, a gather
    /// body whose only takes came from a nested call under an infinite loop
    /// collected forever. Saved/restored around each pull, so nested pulls
    /// compare against their own entry.
    pub(crate) lazy_pull_entry_call_depth: Option<usize>,
    /// Interpreter-path counterpart to `lazy_pull_entry_call_depth`. Some
    /// callbacks are invoked through `call_sub_value`, which records a
    /// `RoutineFrame` but not a VM `call_frames` entry. A take reached through
    /// such a callback is nested just the same and cannot suspend at the take
    /// instruction, because the bounded-pull driver can only resume its own
    /// compiled frame.
    pub(crate) lazy_pull_entry_routine_depth: Option<usize>,
    /// Number of active loop-local scopes (`topic_state.loop_local_vars`) at
    /// entry to the innermost lazy-gather pull. A sunk lazy `map`/`grep` in
    /// the gather body may suspend between its elements only when no loop op
    /// of the body is active (`vm_sink_lazy_pipe.rs`): loop ops resume from
    /// their own state, which a mid-op suspension would not record.
    pub(crate) lazy_pull_entry_loop_depth: Option<usize>,
    pub(crate) rw_map_topic_capture: Option<Value>,
    /// Set by the `.map`/`.grep` loops when a `last` in the callback stopped
    /// them, to the loop-handler depth of the loop that caught it
    /// (`loop_handler_depth::loop_handler_depth`). A deferred `.map`/`.grep`
    /// Seq pulled a prefix at a time (`pull_map_grep_prefix`) reads it to tell
    /// "the callback said `last`" from "this chunk of the source ran out",
    /// since the loops swallow the signal; the depth keeps a `last` caught by
    /// a loop nested inside the callback from counting.
    pub(crate) map_grep_last_depth: Option<usize>,
    /// Next routine-invocation id this interpreter will hand out, and one past
    /// the end of the block it was claimed from (see `NEXT_INVOCATION_ID_BLOCK`).
    /// Equal when the block is exhausted, which is the refill condition; both
    /// start at 0, so the first call claims a block (see `take_invocation_id`).
    pub(crate) next_invocation_id: u64,
    pub(crate) invocation_id_block_end: u64,
    /// A `start` body's park/resume state (ADR-17790).
    pub(crate) task_park: super::start_task::TaskPark,
}

impl AsyncState {
    /// A spawned thread starts with no gather, lazy pull, supply or react in
    /// progress (as `spawn_clone` did field by field).
    // Cost: O(1).
    pub(crate) fn fork_for_thread(&self) -> Self {
        Self::default()
    }
}

/// The outcome of running a cold `supply { }` body at `whenever` time.
pub(crate) struct PreRunOnDemand {
    pub(crate) emitter_supplier_id: u64,
    /// Index of the `StreamConsumer` registered before the body ran, so its
    /// plain emits reach the `whenever` callback as they happen.
    pub(crate) stream_idx: usize,
    pub(crate) done_promise: crate::value::SharedPromise,
    pub(crate) result: Result<Value, RuntimeError>,
    pub(crate) emitted: Vec<Value>,
    pub(crate) body_ran_done: bool,
    /// Taken before the body ran: what a thread the body started emits is
    /// kept until the drive loop subscribes to the emitter.
    pub(crate) setup: crate::runtime::native_methods::TapSetupHold,
}
