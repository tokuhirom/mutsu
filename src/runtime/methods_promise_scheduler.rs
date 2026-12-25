//! ADR-0105 D1: a promise carries the scheduler it was constructed under.
//!
//! Rakudo binds `Promise.new(:$scheduler = $*SCHEDULER)` at every promise it
//! makes (`.in`/`.at`, `start`, `.then` results, `allof`/`anyof`, ...), reads
//! it back through `.scheduler`, and cues a `start` body through a user
//! `$*SCHEDULER`. mutsu keeps only *user* schedulers on the promise; a
//! built-in one stays `None` and keeps the native deadline-heap / worker-pool
//! paths, which are observationally identical and much cheaper.

use super::*;
use crate::symbol::Symbol;

const THUNK_VOW_VAR: &str = "__mutsu_thunk_vow";
const THUNK_ARG_VAR: &str = "__mutsu_thunk_arg";

impl Interpreter {
    /// The `$*SCHEDULER` currently in effect, but only when it is a
    /// *user-defined* scheduler — a class that is not one of the built-ins.
    ///
    /// Raku defines `Promise.in($t)` as `$*SCHEDULER.cue({ ... }, :in($t))`, so
    /// swapping `$*SCHEDULER` (e.g. for `Test::Scheduler`'s virtual time)
    /// redirects every timed promise. mutsu drives the built-in schedulers
    /// straight off the shared deadline heap, which is much cheaper and
    /// observationally identical, so only a user scheduler needs the real
    /// `.cue` dispatch.
    pub(in crate::runtime) fn user_scheduler(&mut self) -> Option<Value> {
        let sched = self.env().get("*SCHEDULER")?.deref_container();
        let ValueView::Instance { class_name, .. } = sched.view() else {
            return None;
        };
        if is_builtin_scheduler(&sched) {
            return None;
        }
        // Only a scheduler that actually provides `cue` can drive the promise.
        self.types.class_has_method(class_name.as_str(), "cue")
            .then_some(sched)
    }

    /// The `$*SCHEDULER` in effect when it is a `CurrentThreadScheduler`
    /// instance. `start` cues its body through it (the native `.cue` runs
    /// inline), so the promise is already resolved when `start` returns.
    // Cost: O(1).
    pub(in crate::runtime) fn current_thread_scheduler(&mut self) -> Option<Value> {
        let sched = self.env().get("*SCHEDULER")?.deref_container();
        matches!(
            sched.view(),
            ValueView::Instance { class_name, .. } if class_name == crate::sym!("CurrentThreadScheduler")
        )
        .then_some(sched)
    }


    /// The scheduler a new promise binds (ADR-0105 D1), as Rakudo's
    /// `Promise.new(:$scheduler = $*SCHEDULER)` does: an explicit
    /// `:scheduler` wins, else the dynamic `$*SCHEDULER`. Only a *user*
    /// scheduler is kept; a built-in one binds as `None` (mutsu's native
    /// paths). An explicit non-scheduler value (`Promise.new(scheduler =>
    /// 42)`) is kept as given, since `.scheduler` must hand it back.
    pub(in crate::runtime) fn promise_scheduler_binding(
        &mut self,
        explicit: Option<Value>,
    ) -> Option<Value> {
        match explicit {
            Some(sched) if sched.is_nil() || is_builtin_scheduler(&sched) => None,
            Some(sched) => Some(sched),
            None => self.user_scheduler(),
        }
    }

    /// A new planned promise of class `class_name`, bound to the scheduler
    /// `Promise.new` would bind (see [`Self::promise_scheduler_binding`]).
    pub(in crate::runtime) fn new_bound_promise(
        &mut self,
        class_name: Symbol,
        explicit_scheduler: Option<Value>,
    ) -> SharedPromise {
        let promise = SharedPromise::new_with_class(class_name);
        promise.set_scheduler(self.promise_scheduler_binding(explicit_scheduler));
        promise
    }

    /// `Promise.scheduler`: the bound user scheduler, else the built-in one
    /// (the process `$*SCHEDULER`, which is what an unbound promise was
    /// constructed under).
    pub(crate) fn promise_scheduler_value(&mut self, shared: &SharedPromise) -> Value {
        if let Some(sched) = shared.scheduler() {
            return sched;
        }
        match self.env().get("*SCHEDULER").map(Value::deref_container) {
            Some(sched) if is_builtin_scheduler(&sched) => sched,
            _ => Value::make_instance(
                crate::sym!("ThreadPoolScheduler"),
                std::collections::HashMap::new(),
            ),
        }
    }


    /// `start { ... }` / `Promise.start`: under a bound user scheduler the
    /// body is cued through that scheduler's `.cue`, as Rakudo does
    /// (`Test::Time`'s `:auto-advance` escapes a virtual-time scheduler with
    /// an explicit `:scheduler($orig)` for exactly this reason); otherwise it
    /// runs on the worker pool.
    // Cost: O(1) on the pool path; O(cue) for a user scheduler, cue = the
    // user scheduler's `.cue` method.
    pub(in crate::runtime) fn start_callable_promise(
        &mut self,
        block: Value,
        class_name: Symbol,
        scheduler: Option<Value>,
    ) -> Result<Value, RuntimeError> {
        let Some(scheduler) = scheduler else {
            return Ok(self.spawn_callable_promise(block, class_name));
        };
        let promise = SharedPromise::new_with_class(class_name);
        promise.set_scheduler(Some(scheduler.clone()));
        // The body's outcome resolves the promise, so the runtime holds its
        // vow — the same as the pool path.
        promise.mark_vowed();
        let block = strip_start_block_topics(block);
        let thunk = promise_start_thunk(&promise, block);
        // TODO: Rakudo also passes `:catch(-> $ex { $vow.break($ex) })`; the
        // thunk breaks the promise itself instead, because a synthesized
        // block has no parameter list to receive the exception with.
        self.call_method_with_values(scheduler, "cue", vec![thunk])?;
        Ok(Value::promise(promise))
    }




    /// `__mutsu_run_start($promise, &block)`: run a scheduler-cued `start`
    /// body on the current thread and resolve the vowed promise with its
    /// outcome (Rakudo's `$vow.keep(code())` / `:catch` pair).
    // Cost: O(1) plus the block's own cost.
    pub(in crate::runtime) fn run_cued_start_body(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let [promise, block] = args else {
            return Err(RuntimeError::new("__mutsu_run_start takes a promise and a block"));
        };
        let ValueView::Promise(promise) = promise.view() else {
            return Err(RuntimeError::new("__mutsu_run_start takes a promise and a block"));
        };
        let block = block.clone();
        promise.set_thread_id(crate::runtime::current_mutsu_thread_id());
        // The body's failure breaks `promise`, so no `CATCH` around the cue
        // site may run for it (ADR-0072): keep it behind a catch marker.
        let result = self.with_catch_marker(|this| {
            crate::vm::guard_worker_panic(|| this.call_value(block, vec![]))
        });
        let (kept, value) = match result {
            Ok(v) => (true, v),
            Err(e) => {
                let error_val = e
                    .exception
                    .map(|ex| *ex)
                    .unwrap_or_else(|| Value::str(e.message.into_owned()));
                (false, error_val)
            }
        };
        let _ = self.resolve_promise_dispatching(&promise, kept, value, None)?;
        Ok(Value::NIL)
    }

    /// Resolve `promise` from a site that can call into a user scheduler: a
    /// promise bound to one has its subscribers dispatched through that
    /// scheduler's `.cue` (ADR-0105 D2), on this thread and with this
    /// interpreter's dynamic scope — `Test::Scheduler` finds its
    /// `@*TEST-SCHEDULER-NESTED` through it. `output` replaces the captured
    /// output (a `.then` result); without it an already-resolved promise is
    /// refused with its status, as `try_keep`/`try_break` do.
    // Cost: O(s) plus O(cue) for a user scheduler, s = subscribers, cue = the
    // user scheduler's `.cue` method.
    pub(in crate::runtime) fn resolve_promise_dispatching(
        &mut self,
        promise: &SharedPromise,
        kept: bool,
        value: Value,
        output: Option<(String, String)>,
    ) -> Result<Result<(), String>, RuntimeError> {
        match promise.resolve_for_dispatch(kept, value, output) {
            Err(status) => Ok(Err(status)),
            Ok(None) => Ok(Ok(())),
            Ok(Some(dispatch)) => self.cue_user_dispatch(dispatch).map(Ok),
        }
    }

    /// Cue `dispatch` through its user scheduler as
    /// `.cue(&dispatcher, :catch)` (Rakudo's F1). If the scheduler cannot be
    /// called, the subscribers are dispatched the built-in way so no awaiter
    /// is stranded, and the error propagates.
    fn cue_user_dispatch(
        &mut self,
        dispatch: crate::value::promise_wake::UserDispatch,
    ) -> Result<(), RuntimeError> {
        let scheduler = dispatch.scheduler().clone();
        let promise = dispatch.promise().clone();
        let id = crate::value::promise_wake::register_user_dispatch(dispatch);
        let dispatcher =
            routine_thunk(RUN_DISPATCH, Value::promise(promise), Value::int(id as i64));
        // The dispatcher only runs native subscribers and never throws; the
        // `:catch` is there because Rakudo passes one (a scheduler may branch
        // on it, as `Test::Scheduler` does).
        let catch = synthesized_thunk("thunk:empty", Vec::new(), Env::new());
        let named_catch = Value::pair("catch".to_string(), catch);
        match self.call_method_with_values(scheduler, "cue", vec![dispatcher, named_catch]) {
            Ok(_) => Ok(()),
            Err(e) => {
                if let Some(dispatch) = crate::value::promise_wake::take_user_dispatch(id) {
                    dispatch.run_builtin();
                }
                Err(e)
            }
        }
    }

}

/// Whether `value` is one of the built-in schedulers (instance or type
/// object), which mutsu drives natively instead of through `.cue`.
fn is_builtin_scheduler(value: &Value) -> bool {
    let name = match value.view() {
        ValueView::Instance { class_name, .. } => class_name,
        ValueView::Package(name) => name,
        _ => return false,
    };
    name == crate::sym!("Scheduler")
        || name == crate::sym!("ThreadPoolScheduler")
        || name == crate::sym!("CurrentThreadScheduler")
        || name == crate::sym!("FakeScheduler")
}

/// A zero-arg bare block whose body is `body`, as a first-class
/// `Callable` a user scheduler can store and invoke later. The body is a
/// single call into a native method on a literal instance, so the block
/// itself does no work of its own.
pub(in crate::runtime) fn synthesized_thunk(
    key: &str,
    body: Vec<crate::ast::Stmt>,
    env: Env,
) -> Value {
    let chunk = crate::runtime::synthesized_closure_code(key, &[], &[], &body);
    let mut thunk = Value::make_sub_compiled(crate::sym!(""), Vec::<String>::new(), Vec::<crate::ast::ParamDef>::new(), body, env, chunk);
    if let ValueView::Sub(data) = thunk.view() {
        let mut data = (**data).clone();
        data.package = crate::sym!("GLOBAL");
        // The captured names are the thunk's own: they win over a thunk
        // of the same shape running in the caller's frame.
        data.authoritative_captures = vec![
            Symbol::intern(THUNK_VOW_VAR),
            Symbol::intern(THUNK_ARG_VAR),
        ];
        thunk = Value::sub_value(crate::gc::Gc::new(data));
    }
    thunk
}

/// Raku gives each `start` block fresh `$/` and `$!`: strip them from the
/// closure's captured env so they don't override the thread's fresh Nil
/// values.
pub(in crate::runtime) fn strip_start_block_topics(block: Value) -> Value {
    let ValueView::Sub(data) = block.view() else {
        return block;
    };
    let mut new_data = (**data).clone();
    new_data.env.remove("/");
    new_data.env.remove("!");
    new_data.env.remove("$/");
    new_data.env.remove("$!");
    Value::sub_value(crate::gc::Gc::new(new_data))
}

/// The routine a scheduler-cued `start` block calls ([`promise_start_thunk`]).
const RUN_START: &str = "__mutsu_run_start";
/// The routine a scheduler-cued dispatcher calls
/// ([`Interpreter::cue_user_dispatch`]).
const RUN_DISPATCH: &str = "__mutsu_run_dispatch";

/// The block a user scheduler is cued with for `start`: its body is
/// `__mutsu_run_start($promise, &block)`, which runs `block` and keeps or
/// breaks the promise with its outcome.
fn promise_start_thunk(promise: &SharedPromise, block: Value) -> Value {
    routine_thunk(RUN_START, Value::promise(promise.clone()), block)
}

/// A zero-arg block whose body is `routine($first, $second)`, a call of a
/// native routine.
fn routine_thunk(routine: &'static str, first: Value, second: Value) -> Value {
    // As in `vow_method_thunk`: the arguments ride in the captured env, so
    // every thunk of one routine shares a single compiled body.
    let mut env = Env::new();
    env.insert(THUNK_VOW_VAR.to_string(), first);
    env.insert(THUNK_ARG_VAR.to_string(), second);
    let body = vec![crate::ast::Stmt::Expr(crate::ast::Expr::Call {
        name: Symbol::intern(routine),
        args: vec![
            crate::ast::Expr::Var(THUNK_VOW_VAR.to_string()),
            crate::ast::Expr::Var(THUNK_ARG_VAR.to_string()),
        ],
        listop: false,
    })];
    synthesized_thunk(&format!("thunk:routine:{routine}"), body, env)
}

/// A zero-arg block whose body is `$vow.<method>(arg)`, `$vow` being a
/// `Promise::Vow` on `promise`.
pub(super) fn vow_method_thunk(promise: &SharedPromise, method: &str, arg: Value) -> Value {
    let mut vow_attrs = std::collections::HashMap::new();
    vow_attrs.insert("promise".to_string(), Value::promise(promise.clone()));
    let vow = Value::make_instance(crate::sym!("Promise::Vow"), vow_attrs);
    // The vow and the argument ride in the captured env, so every thunk
    // of one method shares a single compiled body.
    let mut env = Env::new();
    env.insert(THUNK_VOW_VAR.to_string(), vow);
    env.insert(THUNK_ARG_VAR.to_string(), arg);
    let body = vec![crate::ast::Stmt::Expr(crate::ast::Expr::MethodCall {
        target: Box::new(crate::ast::Expr::Var(THUNK_VOW_VAR.to_string())),
        name: Symbol::intern(method),
        args: vec![crate::ast::Expr::Var(THUNK_ARG_VAR.to_string())],
        modifier: None,
        quoted: false, sugar: false,
    })];
    synthesized_thunk(&format!("thunk:vow:{method}"), body, env)
}

/// `__mutsu_run_dispatch($promise, $id)`: the body of the block
/// [`crate::runtime::Interpreter::cue_user_dispatch`] cued — run the registered dispatch here.
// Cost: O(s), s = subscribers (each wake also waits for its awaiter's
// next blocking point, ADR-0105 D3).
pub(in crate::runtime) fn run_cued_dispatch(args: &[Value]) -> Value {
    if let Some(id) = args.get(1).and_then(Value::as_int)
        && let Some(dispatch) = crate::value::promise_wake::take_user_dispatch(id as u64)
    {
        dispatch.run();
    }
    Value::NIL
}
