//! `await` asks `$*AWAITER`.
//!
//! Rakudo's `await` hands its awaitables to the awaiter in the dynamic
//! variable `$*AWAITER`. mutsu waits natively for the built-in awaiters (the
//! process's `Awaiter::Blocking` and a pool worker's own), which is cheaper
//! and observationally the same; only an awaiter the program bound itself is
//! called, the way a user `$*SCHEDULER` is the only scheduler that is cued
//! ([`Interpreter::user_scheduler`]).

use super::*;

/// The env key of `$*AWAITER`.
const AWAITER_KEY: &str = "*AWAITER";

/// What `$*AWAITER` reads as when the program bound none: an instance of the
/// pool's awaiter inside a task a pool worker runs, else the type object
/// `Awaiter::Blocking`, as on rakudo.
// Cost: O(1).
pub(crate) fn default_awaiter() -> Value {
    if crate::runtime::worker_pool::in_task() {
        Value::make_instance(
            crate::sym!("ThreadPoolScheduler::ThreadPoolAwaiter"),
            std::collections::HashMap::new(),
        )
    } else {
        Value::package(crate::sym!("Awaiter::Blocking"))
    }
}

/// Whether a task on a pool worker shadows the process binding of the dynamic
/// `key`: the pool's `$*AWAITER` is nearer than `PROCESS::<$AWAITER>`.
// Cost: O(1).
pub(crate) fn pool_task_shadows(key: &str) -> bool {
    key == AWAITER_KEY && crate::runtime::worker_pool::in_task()
}

/// Whether `value` is something `await` waits for as one thing, whatever a
/// list helper could find inside it: a Promise, a Channel or a Supply.
// Cost: O(1).
fn is_one_awaitable(value: &Value) -> bool {
    match value.view() {
        ValueView::Promise(_) | ValueView::Channel(_) => true,
        ValueView::Instance { class_name, .. } => {
            crate::value::supply_class::is_supply_class(class_name)
        }
        _ => false,
    }
}

/// Whether `value` is one of the built-in awaiters (instance or type object),
/// for which `await` waits natively.
// Cost: O(1).
fn is_builtin_awaiter(value: &Value) -> bool {
    let name = match value.view() {
        ValueView::Instance { class_name, .. } => class_name,
        ValueView::Package(name) => name,
        _ => return false,
    };
    name == crate::sym!("Awaiter::Blocking")
        || name == crate::sym!("ThreadPoolScheduler::ThreadPoolAwaiter")
        || name == crate::sym!("Awaiter")
}

impl Interpreter {
    /// The `$*AWAITER` in effect, but only when the program bound one of its
    /// own. The nearest binding on this thread wins; without one, a task on a
    /// pool worker has the pool's awaiter, which is nearer than the process
    /// binding (rakudo's workers declare `my $*AWAITER`), and any other
    /// thread reads `PROCESS::<$AWAITER>`.
    // Cost: O(1), an env probe and, once the program has written a process
    // dynamic, at most a process-stash probe.
    pub(crate) fn user_awaiter(&mut self) -> Option<Value> {
        // (A `my $*AWAITER` whose scope has ended can leave its key behind,
        // holding Nil: that is no binding.)
        let bound = self
            .env()
            .get_sym(crate::sym!(AWAITER_KEY))
            .map(Value::deref_container)
            .filter(|bound| !bound.is_nil());
        let awaiter = match bound {
            Some(bound) => bound,
            None if !self.lexicals.process_dynamics_published()
                || crate::runtime::worker_pool::in_task() =>
            {
                return None;
            }
            None => self.lexicals.get_process_dynamic(AWAITER_KEY)?.deref_container(),
        };
        (!awaiter.is_nil() && !is_builtin_awaiter(&awaiter)).then_some(awaiter)
    }

    /// `await` under a user awaiter, dispatched as rakudo's candidates are:
    /// one defined `Awaitable` goes to `.await`, an undefined lone argument
    /// is refused, and anything else is flattened as `*@awaitables` (the
    /// shared `flat` routine) and goes to `.await-all`. What the awaiter throws reaches the caller
    /// `but X::Await::Died`.
    // Cost: O(a) plus the awaiter's method, a = the arguments and the items
    // of list arguments.
    pub(in crate::runtime) fn await_through_awaiter(
        &mut self,
        awaiter: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // ADR-0058: a lazy `.map` of `start` blocks has no Promises until it
        // is reified.
        self.reify_map_grep_seq_args(args)?;
        let lone = match args {
            [arg] => Some(arg.unwrap_varref().deref_container()),
            _ => None,
        };
        let asked = match lone {
            Some(one) if !crate::runtime::types::value_is_defined(&one) => {
                return Err(self.await_refusal(&one, true));
            }
            Some(one) if is_one_awaitable(&one) || self.type_matches_value("Awaitable", &one) => {
                self.call_method_with_values(awaiter, "await", vec![one])
            }
            _ => {
                // `*@awaitables` flattens as `flat` does: a list gives its
                // items, an itemized one and an Array's elements stay whole.
                let mut awaitables = Vec::new();
                for arg in args {
                    let arg = arg.unwrap_varref().deref_container();
                    crate::builtins::flat_val(&arg, &mut awaitables, true);
                }
                for awaitable in &mut awaitables {
                    *awaitable = awaitable.deref_container();
                }
                self.call_method_with_values(awaiter, "await-all", vec![Value::array(awaitables)])
            }
        };
        asked.map_err(|e| self.died_in_awaiter(e))
    }

    /// Hand the `react` block `block` to an awaiter of the program's own, as
    /// rakudo's `REACT` does: `$*AWAITER.await` of an `Awaitable` that runs
    /// the block when it is awaited or subscribed to.
    // Cost: O(1) plus the awaiter's method.
    pub(crate) fn react_through_awaiter(
        &mut self,
        awaiter: Value,
        block: Value,
    ) -> Result<(), RuntimeError> {
        let awaitable = self.call_function("MUTSU_AWAIT::react-awaitable", vec![block])?;
        self.call_method_with_values(awaiter, "await", vec![awaitable])
            .map(|_| ())
    }

    /// The block of the `react` that `args`, the arguments of an `await`,
    /// ask to wait for, when that is all they ask for.
    // Cost: O(1).
    pub(in crate::runtime) fn awaited_react_block(&mut self, args: &[Value]) -> Option<Value> {
        let [arg] = args else { return None };
        let awaitable = arg.unwrap_varref().deref_container();
        match awaitable.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name == crate::sym!("Rakudo::Internals::ReactAwaitable") => {
                attributes.as_map().get("react-block").cloned()
            }
            _ => None,
        }
    }

    /// The error an awaiter's method ended with, as the `await` reports it:
    /// an exception gains `X::Await::Died` unless it has it; a control
    /// signal passes through.
    // Cost: O(1) plus the role mix-in.
    pub(in crate::runtime) fn died_in_awaiter(&mut self, e: RuntimeError) -> RuntimeError {
        if e.control.is_some() || e.is_leave {
            return e;
        }
        let cause = match &e.exception {
            Some(ex) => (**ex).clone(),
            None => Value::str(e.message.to_string()),
        };
        if self.type_matches_value(crate::runtime::wrapper_role_gist::AWAIT_DIED_ROLE, &cause) {
            return e;
        }
        self.await_died_error(cause)
    }
}
