//! Cross-thread `once { ... }` result store.
//!
//! Raku's `once` fires exactly once per *clone* of the enclosing code object,
//! and a clone is shared across every thread it runs on — so a `once` block in a
//! sub called from `start { ... }` on several workers must fire only once in
//! total. mutsu keys each `once` site by its clone and op position ([`OnceKey`]) and
//! stores the fired result here. The store is wrapped in an `Arc` and shared by
//! handle (not by value) into every spawned thread's interpreter clone, so all
//! threads see one another's fires.
//!
//! To make "fires once" hold under a genuine race (two workers reaching the same
//! `once` before either records a result), a claim protocol is used: the first
//! thread to arrive installs a `Running` marker, runs the body with the lock
//! released, then records `Done`; a second thread that finds `Running` waits on
//! the condvar until the result appears. A thread that re-enters its own
//! in-progress `once` (a recursive `once` body) does not deadlock — it is served
//! `Nil` instead of blocking on itself.

use crate::state_scope::StateScopeId;
use crate::symbol::Symbol;
use crate::value::Value;
use rustc_hash::FxHashMap;
use std::sync::{Condvar, Mutex};
use std::thread::ThreadId;

/// The state of one `once` site.
enum OnceSlot {
    /// A thread is currently evaluating the body; carries the claimer's id so a
    /// recursive re-entry from the same thread is not mistaken for a peer wait.
    Running(ThreadId),
    /// The body finished; carries its result value (reused by every later hit).
    Done(Value),
}

/// What fires once: a site in the code, together with the clone of the code
/// object it fires once for (`Interpreter::once_scope_key`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum OnceKey {
    /// A `once` in a method: the class that owns the method, its name, the
    /// op's position and the multi candidate.
    Method {
        package: Symbol,
        name: Symbol,
        op: usize,
        candidate: u64,
    },
    /// A `once` in a block, by the state scope of the block's clone.
    Block { scope: StateScopeId, op: usize },
    /// A `once` in a sub or closure, by the id of its clone.
    Callable { id: i64, op: usize, candidate: u64 },
    /// A `once` in a candidate of a `multi sub`, by its declaration.
    Candidate { declaration: u64, op: usize },
    /// A `once` outside any of them, by the innermost bare block.
    Bare { scope: u64, op: usize },
    /// The `FIRST` flag of a block's clone.
    First(Option<StateScopeId>),
    /// A `BEGIN` kept inside a routine, by its compile-time site.
    Begin(u64),
    /// An `augment` inside a routine, by its compile-time site.
    Augment(u64),
}

/// Shared, thread-safe store of `once` results, keyed by site.
#[derive(Default)]
pub(crate) struct OnceStore {
    map: Mutex<FxHashMap<OnceKey, OnceSlot>>,
    cv: Condvar,
}

/// Outcome of trying to claim a `once` site.
pub(crate) enum OnceClaim {
    /// The site already fired; here is its cached value.
    Cached(Value),
    /// This thread now owns the claim and must run the body, then call
    /// [`OnceStore::fulfill`] (on success) or [`OnceStore::abandon`] (on error).
    Claimed,
}

impl OnceStore {
    /// Look up `key`; return its cached value, or claim it for this thread.
    ///
    /// If another thread holds the claim, block until it publishes a result (or
    /// abandons it, in which case this thread takes over the claim).
    pub(crate) fn claim(&self, key: OnceKey) -> OnceClaim {
        let mut map = self.map.lock().unwrap();
        loop {
            match map.get(&key) {
                Some(OnceSlot::Done(v)) => return OnceClaim::Cached(v.clone()),
                // A recursive `once` body re-entering its own site: don't wait on
                // ourselves. Treat as not-yet-produced and yield `Nil` upstream.
                Some(OnceSlot::Running(owner)) if *owner == std::thread::current().id() => {
                    return OnceClaim::Cached(Value::NIL);
                }
                Some(OnceSlot::Running(_)) => {
                    map = self.cv.wait(map).unwrap();
                    // Re-check the slot: the owner may have fulfilled or abandoned.
                }
                None => {
                    map.insert(key, OnceSlot::Running(std::thread::current().id()));
                    return OnceClaim::Claimed;
                }
            }
        }
    }

    /// The value of `key`, when its site has fired. Claims nothing.
    // Cost: O(1), one lock.
    pub(crate) fn fired(&self, key: OnceKey) -> Option<Value> {
        match self.map.lock().ok()?.get(&key)? {
            OnceSlot::Done(v) => Some(v.clone()),
            OnceSlot::Running(_) => None,
        }
    }

    /// Publish the result of a claimed site and wake any waiters.
    pub(crate) fn fulfill(&self, key: OnceKey, value: Value) {
        let mut map = self.map.lock().unwrap();
        map.insert(key, OnceSlot::Done(value));
        drop(map);
        self.cv.notify_all();
    }

    /// Release a claimed site without a result (the body threw); a waiter — or a
    /// later call — may retry it. Wakes waiters so one of them re-claims.
    pub(crate) fn abandon(&self, key: OnceKey) {
        let mut map = self.map.lock().unwrap();
        map.remove(&key);
        drop(map);
        self.cv.notify_all();
    }

    /// Visit every fired result value (GC root marking).
    pub(crate) fn visit_done_values(&self, mut f: impl FnMut(&Value)) {
        let map = self.map.lock().unwrap();
        for slot in map.values() {
            if let OnceSlot::Done(v) = slot {
                f(v);
            }
        }
    }
}
