# A GC stop-the-world no longer deadlocks against a waiter leaving its wait

A thread waiting on a condvar in a stop-the-world-aware wait (an `await` on a promise, a `Lock`) counts itself quiescent while it waits. When the wait was satisfied, it left that state while still holding the condvar's mutex. If a stop-the-world was requested at that moment, the thread parked until the collection ended, still holding the mutex. The collector had already counted it quiescent and went on to trace the promise, and tracing needs that same mutex. Neither side could move, and the process hung.

IO::Socket::Async::SSL's `t/thread-stress.rakutest` hung in about 1 of 10 runs with `MUTSU_GC_EVERY_CANDIDATE=16 MUTSU_GC_VERIFY=1`. The thread backtraces showed the collector in `Trace for (Mutex<PromiseState>, Condvar)`, blocked on the mutex, and the awaiting thread in `wait_until_released`.

A waiter now leaves without parking (`try_quiescent_exit`). If a stop is requested as it leaves, it stays counted quiescent and goes back to its condvar wait, which releases the mutex so the collector can trace (#19977).
