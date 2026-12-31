//! Running code while holding a `Lock` or a `Lock::Async`: `.protect`, the
//! `ProtectRegion` opcode, and how each of them waits for the lock.

use super::state_lock::*;
use crate::runtime::*;
use crate::value::{AttrMap, ValueView};

/// The lock a `Lock` (or `Lock::Async`) receiver stands for, by its `lock-id`.
// Cost: O(1), one hash lookup.
pub(super) fn lock_of(
    attributes: &AttrMap,
    method: &str,
) -> Result<(u64, std::sync::Arc<LockRuntime>), RuntimeError> {
    let lock_id = match attributes.get("lock-id").and_then(|v| v.as_int()) {
        Some(id) if id > 0 => id as u64,
        _ => {
            return Err(RuntimeError::new(format!(
                "Lock.{method} called on invalid Lock"
            )));
        }
    };
    lock_runtime_by_id(lock_id)
        .map(|lock| (lock_id, lock))
        .ok_or_else(|| RuntimeError::new(format!("Lock.{method} could not find lock state")))
}

/// Whether the receiver is a `Lock::Async`.
// Cost: O(1).
pub(super) fn is_async(attributes: &AttrMap) -> bool {
    attributes
        .get("async")
        .is_some_and(|v| matches!(v.view(), ValueView::Bool(true)))
}

/// How a critical section waits for its lock.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum LockWait {
    /// Blocks the thread (`Lock`).
    Thread,
    /// `Lock::Async.protect`: `$*AWAITER.await(self.lock)`, also when the lock
    /// is free.
    Awaiter,
    /// `Lock::Async.protect-or-queue-on-recursion`: asks the awaiter only when
    /// the lock is held.
    AwaiterWhenHeld,
}

/// How `.protect` waits for the lock of a receiver with these attributes.
// Cost: O(1).
fn protect_wait(attributes: &AttrMap) -> LockWait {
    if is_async(attributes) {
        LockWait::Awaiter
    } else {
        LockWait::Thread
    }
}

/// The lock of a receiver whose class is exactly `Lock` or `Lock::Async`, and
/// how its `.protect` waits for it. Whether user code comes before its built-in
/// methods is asked separately (`native_lever_a_user_override_sym`).
// Cost: O(1), one hash lookup.
pub(crate) fn plain_lock(target: &Value) -> Option<(std::sync::Arc<LockRuntime>, LockWait)> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if class_name != crate::sym!("Lock") && class_name != crate::sym!("Lock::Async") {
        return None;
    }
    let attributes = attributes.to_map();
    lock_of(&attributes, "protect")
        .ok()
        .map(|(_, lock)| (lock, protect_wait(&attributes)))
}

/// A critical section being run: dropping it leaves the section and gives the
/// lock back to the next waiter.
struct HeldLock<'a> {
    interp: &'a mut Interpreter,
    lock: &'a LockRuntime,
    me: std::thread::ThreadId,
    /// Taken by a promise the awaiter waited for, which no thread owns.
    by_promise: bool,
}

impl Drop for HeldLock<'_> {
    // Cost: O(1).
    fn drop(&mut self) {
        self.interp.threads.leave_critical_section();
        let _ = if self.by_promise {
            async_release_lock(self.lock)
        } else {
            release_lock(self.lock, self.me)
        };
    }
}

impl Interpreter {
    /// `Lock.protect(&code)`: call `code` holding the lock. Rakudo's `protect`
    /// is a multi on a defined invocant taking one `&code`, so a type object
    /// invocant or any other argument list is `X::Multi::NoMatch` (roast
    /// .../multi-no-match.t).
    // Cost: O(1) plus the wait for the lock and the block's own cost.
    pub(crate) fn lock_protect(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return Err(crate::runtime::methods_signature_errors::builtin_method_no_match(
                target, "protect", args,
            ));
        };
        if args.len() != 1 || !matches!(args[0].view(), ValueView::Sub(..) | ValueView::WeakSub(..))
        {
            return Err(crate::runtime::methods_signature_errors::builtin_method_no_match(
                target, "protect", args,
            ));
        }
        let attributes = attributes.to_map();
        let (_, lock) = lock_of(&attributes, "protect")?;
        self.with_lock_held(&lock, protect_wait(&attributes), |interp| {
            interp.call_sub_value_container(args[0].clone(), Vec::new())
        })
    }

    /// Run `body` holding `lock`: the critical section of both a `.protect`
    /// call and a `ProtectRegion` (ADR-15530 D4). The lock is given back on
    /// every way out of `body`, a Rust panic included.
    ///
    /// A `Lock::Async` is waited for by the awaiter the program bound to
    /// `$*AWAITER`, if there is one. What that dies of is the error, and the
    /// lock is not given back then: as on rakudo, `.lock` has taken it, or its
    /// place in the queue.
    // Cost: O(1) plus the wait for the lock and `body`'s own cost.
    pub(crate) fn with_lock_held<T>(
        &mut self,
        lock: &LockRuntime,
        wait: LockWait,
        body: impl FnOnce(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        let me = current_thread_id();
        let awaiter = match wait {
            LockWait::Thread => None,
            LockWait::Awaiter | LockWait::AwaiterWhenHeld => self.user_awaiter(),
        };
        let by_promise = awaiter.is_some();
        if let Some(awaiter) = awaiter {
            let taken = async_acquire_lock(lock, me)?;
            if wait == LockWait::Awaiter || !taken.is_resolved() {
                self.call_method_with_values(awaiter, "await", vec![Value::promise(taken)])?;
            }
        } else {
            acquire_lock(lock, me)?;
        }
        let held = HeldLock {
            interp: self,
            lock,
            me,
            by_promise,
        };
        // Entering the critical section: pull the latest value of any
        // shared scalar a previous holder committed inside its own
        // critical section (mirrors Semaphore.acquire).
        held.interp.enter_critical_section();
        // A `take` in the block that reaches a lazy pull's limit lets the block
        // finish, as one in a routine does: a pull that suspended in the middle
        // of it would have to leave the critical section half done (#23764).
        held.interp.run_take_deferring_op(body)
    }
}
