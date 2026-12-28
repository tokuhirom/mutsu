//! The one place runtime code gives work an interpreter of its own (#20184).
//!
//! Each thread of a Raku program runs on its own `Interpreter`, a fork of the
//! one that spawned the work (`spawn_clone`). Every fork is made here, so the
//! paths that hand work to another thread are few and visible:
//!
//! - [`Interpreter::cue_on_worker`] and its `_or_reject` / `_joinable` forms
//!   run work on a `$*SCHEDULER` pool worker (ADR-0020), as rakudo runs a
//!   `start` block, a live `Supply.delayed` or `.throttle`, a `hyper`/`race`
//!   batch;
//! - [`Interpreter::fork_for_callback`] is the fork for work a later event
//!   runs: a promise's `.then` waiter, an act loop's taps, a timer's cue, a
//!   react drive loop, a `Thread.start` body.
//!
//! The fork reaches the spawner's lexicals through the cells and objects its
//! env clone carries (ADR-16595).

use super::*;

impl Interpreter {
    /// Run `work` on a pool worker, with a fork of this interpreter.
    // Cost: the fork (O(e), e = the env entries it copies), plus the pool's
    // O(1) submit.
    pub(crate) fn cue_on_worker(&mut self, work: impl FnOnce(Interpreter) + Send + 'static) {
        let interp = self.fork_for_callback();
        crate::runtime::worker_pool::submit(move || work(interp));
    }

    /// [`Self::cue_on_worker`] for work whose refusal (no thread could be had
    /// for it, ADR-0123) its spawner reports: `reject` gets the reason.
    // Cost: as `cue_on_worker`.
    pub(crate) fn cue_on_worker_or_reject(
        &mut self,
        work: impl FnOnce(Interpreter) + Send + 'static,
        reject: impl FnOnce(&crate::runtime::builtins_system::SpawnError) + Send + 'static,
    ) {
        let interp = self.fork_for_callback();
        crate::runtime::worker_pool::submit_or_reject(move || work(interp), reject);
    }

    /// [`Self::cue_on_worker`] for work its spawner joins.
    // Cost: as `cue_on_worker`.
    pub(crate) fn cue_on_worker_joinable<T: Send + 'static>(
        &mut self,
        work: impl FnOnce(Interpreter) -> T + Send + 'static,
    ) -> crate::runtime::worker_pool::TaskHandle<T> {
        let interp = self.fork_for_callback();
        crate::runtime::worker_pool::submit_joinable(move || work(interp))
    }

    /// A fork of this interpreter for a callback a later event runs on another
    /// thread: a promise's `.then` waiter, an act loop's tap, a timer's cue, a
    /// react drive loop, a `Thread.start` body. The callback reaches its
    /// lexicals through its own captures (ADR-16595).
    // TODO: run each of these as a `$*SCHEDULER` cue too (#20184): a timer as
    // a cue with `:in`/`:every`, `Thread.start` and the react drive loop on a
    // pool worker instead of a thread of their own.
    ///
    /// No fork inherits a `$*AWAITER`: the thread it runs on has its own, a
    /// pool worker the pool's and any other thread the process's, as in
    /// rakudo (`crate::runtime::awaiter`).
    // Cost: the fork, O(e), e = the env entries it copies.
    pub(crate) fn fork_for_callback(&mut self) -> Interpreter {
        let mut fork = self.spawn_clone();
        fork.env_mut().remove_sym(crate::sym!("*AWAITER"));
        fork
    }

    /// A fork for a body with a dynamic scope of its own: what a scheduler is
    /// cued with and a `Thread`'s code see no `my $*x` of the code that made
    /// them (#24166). A `start` block does see them, and takes its fork itself.
    /// The built-in ones (`$*OUT`) stay: the env does not tell a `my $*OUT`
    /// from the process's own.
    // Cost: the fork, O(e), e = the env entries it copies.
    pub(crate) fn fork_for_new_dynamic_scope(&mut self) -> Interpreter {
        let mut fork = self.fork_for_callback();
        for (key, _) in fork.env().tier_dynamic_entries() {
            if !crate::runtime::utils::is_builtin_dynamic_var(key.as_str()) {
                fork.env_mut().remove_sym(key);
            }
        }
        fork
    }
}
