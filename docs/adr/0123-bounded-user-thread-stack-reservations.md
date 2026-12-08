# ADR-0123: User-thread stacks are reserved against an address-space budget, and the pool queues rather than grows past it

- **Status**: Accepted (user approval 2026-09-25; implemented with #9377); §7 amendment (helping a
  refused task, #17392) is **Accepted** (decision: the maintainer, 2026-11-17). D2 (the stack tiers)
  and its §6 amendment are superseded by [ADR-17392](17392-user-thread-stacks-grow-in-segments.md)
- **Deciders**: tokuhirom, Claude
- **Context**: [#9377](https://github.com/tokuhirom/mutsu/issues/9377). Supersedes the growth rule
  of [ADR-0020](0020-shared-worker-pool.md) §3.2 ("grow whenever there are more queued tasks than
  parked workers") and amends [ADR-0100](0100-deep-recursion-raises-on-native-stack-headroom.md)
  point 7 ("every thread that runs user VM code already has the same 256 MiB stack") and its fixed
  16 MiB reserve. Compatible with [ADR-0105](0105-promise-resolution-dispatches-through-the-promise-scheduler.md),
  whose D3/D4 hook the same blocking chokepoint this ADR introduces.

## 1. Context

`Concurrent::PriorityQueue` 0.0.2's `t/02-concurrent.rakutest` starts 64 `start` blocks, each
pushing 500 items. It passes under rakudo, and under mutsu outside the ecosystem sandbox. Inside
the sandbox (`ulimit -v 6000000`, 6 GB of address space) mutsu died:

```
thread 'mutsu-main' panicked at src/runtime/thread_compat.rs:48:33:
failed to spawn worker thread: Os { code: 11, kind: WouldBlock, ... }
```

Three separate things lined up:

1. **Every user-code thread reserved 256 MiB of stack** (ADR-0020 §3.5, ADR-0100 point 7). The
   reservation costs no physical memory, but under `RLIMIT_AS` it is real: 6 GB fits barely twenty
   such stacks next to the heap.
2. **The pool grew on every burst.** ADR-0020 §3.2 grew whenever no worker was idle, because
   mutsu's `await` holds its thread and a queued task may be exactly what a busy worker waits for.
   The rule could not tell a worker that is *blocked* from one that is merely *busy*, so 64
   CPU-bound tasks got 64 threads — 16 GiB of reservations — where rakudo (whose
   `ThreadPoolScheduler` caps at `max_threads`, 8 × cores) queues.
3. **A refused thread was a panic.** `thread_compat::spawn_thread` `.expect()`ed the spawn, so
   `pthread_create`'s `EAGAIN` took down the whole process, with nothing for `try` to catch.

Waiting for `pthread_create` to fail is also the wrong signal on its own: the address space left
at that moment is what the heap needs too, and the next `malloc` failure is a Rust *abort*. (It was
observed while building the regression test: at a few MB of headroom, `memory allocation of 1 bytes
failed` killed the process.) The limit has to be respected *before* the thread is attempted.

## 2. Decision

### D1. Thread stacks are reserved against a budget

`runtime::stack_budget` keeps a count of the stack bytes reserved by live user-code threads and a
budget: **half of the soft `RLIMIT_AS`**, or no budget when the address space is unlimited (the
normal case outside sandboxes and containers with `ulimit -v`). `MUTSU_STACK_BUDGET_MB` overrides
it, for tests and for limits the process cannot see. A reservation is released when its thread
exits. The main thread's stack predates the budget and is not counted.

Half, not all: the rest is for the heap, the JIT, malloc's per-thread arenas and the binary. The
exact fraction is not load-bearing — anything that leaves the heap a comparable share works — and
it is the one number here to revisit with data.

### D2. Stacks come in tiers: 256, 64 and 32 MiB

`STACK_TIERS = [256 MiB, 64 MiB, 32 MiB]`. Optional growth (D3) takes only the full 256 MiB
tier — so which worker a task lands on never changes how deeply it may recurse. A thread that
*has to* exist steps down the tiers, past the budget if it must: the budget is the line for
optional growth, not a hard cap.

ADR-0100's guard keeps working on every tier: its reserve becomes `min(16 MiB, stack / 4)` (8 MiB
on the 32 MiB tier, still above the ~5 MiB worst-case check-interval overshoot of a debug build),
and 32 MiB becomes the smallest guardable stack. On a smaller stack, deep recursion raises its
catchable `Too deep recursion` earlier. Nothing crashes.

### D3. The pool grows by a blocked-aware rule

The pool now counts **blocked** workers: a pool worker inside a task that enters
`gc::block_quiescent` or `gc::wait_until` — the chokepoints every blocking wait in mutsu already
goes through (`await`, channel receive, `sleep`, a join, lock waits) — is blocked until it leaves.
With *unclaimed* meaning "queued tasks no idle or starting worker is about to take":

| state | action |
|---|---|
| no unclaimed task | nothing |
| no worker is **running** (all blocked, or none exist) | grow, `Required` (D2 step-down) |
| fewer than `8 × cores` workers are active (not blocked), and a full stack fits the budget | grow, `Budgeted` |
| otherwise | **queue**: a running worker will come back for it |

The rule is evaluated on every `submit` *and* the moment a worker blocks, so the deadlock
ADR-0020 §3.2 guarded against is still impossible: if a running worker blocks on something only a
queued task can resolve, its own block is what grows the pool. The `8 × cores` soft cap is
rakudo's `max_threads` default, so past it mutsu queues where rakudo queues.

The same burst that died in #9377 now runs on a handful of workers. Under a 3 GB limit, a 64-task
CPU-bound burst uses 8 workers; under `MUTSU_STACK_BUDGET_MB=0` it uses one.

### D4. A refused thread is a catchable error, never a panic

`thread_compat::spawn_thread` returns `io::Result`; the GC registration taken for an unborn worker
is handed back (`gc::abort_unborn_worker`) when the OS refuses it. Callers raise `X::AdHoc`
(`Could not create a new Thread: <reason>` — MoarVM reports a refused thread as an ad-hoc
exception too):

- `start` / `Promise.start`: the pool rejects the task, and its promise breaks with the error;
- `Thread.start` / `Thread.run`, `Supply.Promise`'s drive thread, slang activation and
  `Promise.allof`'s combinator thread: the error is raised at the call.

A pool task is rejected only when a `Required` growth fails — every tier refused by the OS, and
no running worker left to take it. A fire-and-forget task with no waiter to tell (a supply
callback) is dropped with a diagnostic on stderr.

## 3. Consequences

- `Concurrent::PriorityQueue`'s burst, and any `start` burst under `ulimit -v`, completes.
- A burst of CPU-bound `start` blocks no longer spawns a thread per task on an unlimited machine
  either: it caps at `8 × cores` active workers. That is also what rakudo does.
- **Busy-waiting across pool tasks can hang past the cap.** A task that spins, without any
  blocking call, on something only a *queued* task will do is now stuck once the cap (or budget)
  is reached and every worker spins. This is rakudo's behaviour at `max_threads` too, and a
  spin with a `sleep` in it is fine (sleep is a blocking chokepoint). ADR-0105 D4's 10 ms tick,
  when it lands, is the natural place for a spin-escape if one is ever needed.
- **Stack depth is no longer uniform across user threads** (ADR-0100 point 7). It is uniform for
  every thread created by optional growth, and only a thread created under pressure (every
  worker blocked, over budget; or an explicit `Thread` over budget) gets a smaller stack.
- **Remaining panics (resolved by #9401).** The default-stack service threads (timer driver,
  socket pumps, `Proc::Async` readers, signal reader, `IO::Path.watch`) used to `.expect()` their
  spawn through a panicking `spawn_gc_helper_thread` wrapper. Every call site now uses
  `try_spawn_gc_helper_thread` and reports a refusal as the catchable `X::AdHoc` (raised, or
  carried by the broken `Proc::Async.start` promise after the child is killed and reaped); the
  process-lifetime timer driver and signal reader stay unstarted on refusal and are retried by
  the next registration. The wrapper is gone.

## 4. Alternatives considered

- **Smaller stacks for everyone.** Moves the cliff (a 256-task burst hits the same limit at
  64 MiB) and costs every program recursion depth for a problem only limited address spaces have.
- **Wait for `pthread_create` to fail, then degrade.** Rejected in §1: the heap needs that same
  headroom, and a failed allocation is an uncatchable abort.
- **Queue whenever the budget is spent, regardless of blocked workers.** Deadlocks nested
  `start` + `await` (every worker blocked on a queued task); D3's `Required` row is what prevents
  it.
- **Cap the pool at `cores`.** Tighter for CPU-bound bursts, but it widens the busy-wait hazard
  above from rakudo's threshold to a much lower one; `8 × cores` matches the reference.
- **A supervisor thread (rakudo-style) that grows on stalled queues.** Unneeded for correctness:
  every blocking wait is already observed at the chokepoint. ADR-0105 D4 plans a 10 ms tick for an
  unrelated ordering reason; it can take over that role if the busy-wait case ever matters.

## 5. Amendment (2026-09-28): `Required` growth steps down inside the budget, and malloc arenas are capped

§3's first consequence, "any `start` burst under `ulimit -v` completes", did not hold for a burst
of workers that all **block**. The JobQueue distribution's `t/01-queue` parks 32 `start` callers
on one `await`. Under the ecosystem sandbox's 6 GB limit it died with `memory allocation of N bytes
failed`. A 48-worker variant broke about a third of its promises with `Could not create a new
Thread: Resource temporarily unavailable`. Two things spent the address space that D1 leaves for
the heap:

1. **The step-down retried the full tier past the budget.** When the budget, not the OS, refused
   the 256 MiB stack, a `Required` thread took 256 MiB anyway (`reserve_over_budget(256 MiB)`), so
   every blocked-pool thread was full-size until the OS itself said no. A measured process held 18
   such stacks, 4.6 GB against a 3 GB budget. D2 now reads as its text says: a `Required` thread
   takes the largest *smaller* tier that still fits the budget, and only when none fits does it
   go past the budget, with the **smallest** tier (32 MiB). `Budgeted` growth is unchanged and
   still takes only the full tier.
2. **glibc's per-thread arenas.** Each arena reserves 64 MiB of address space, glibc creates up to
   `8 × cores` of them as threads contend, and D1's "the rest is for the heap, the JIT, malloc's
   per-thread arenas" had no bound on the arena share. With the step-down fixed, 48 parked workers
   still failed on arenas alone (33/48 kept; `MALLOC_ARENA_MAX=4` or `8` made it 48/48). When
   `RLIMIT_AS` is set, `stack_budget::cap_malloc_arenas` now runs once at startup and sets
   `M_ARENA_MAX` to `limit / 16 / 64 MiB`, never below 2 (5 arenas under 6 GB). An explicit
   `MALLOC_ARENA_MAX` from the user wins, and nothing changes without a limit. Threads past the
   cap share arenas, which costs some allocator contention inside a sandbox and nothing else.

Pinned by `t/concurrency/thread-lock/thread-pool-stack-budget.t`, which gains the 48-parked-worker
case under a 6 GB `ulimit -v`. Measured, it fails both before this amendment and with only the
step-down fix (without the arena cap).

## 6. Amendment (2026-11-11): a release build steps down to 4 MiB

§5 made a burst of **parked** workers fit, up to a point: past the budget each one still takes
the smallest tier, 32 MiB. Log::Dispatch's `t/040-threaded` parks 500 `start` blocks on one
`await` (#17392). Under the sandbox's 6 GB limit that needs 3 GB for the dozen full-size workers
optional growth made, plus 488 × 32 MiB -- three times what is left. After ~150 workers the OS
refused the thread, the task was rejected, its `$ready` promise was never kept, and the main
thread waited for ever. Rakudo parks an `await` as a continuation and needs no thread for it.

The 32 MiB floor is a **debug-build** number. It exists so that ADR-0100's reserve (a quarter of
the stack) covers one check interval's worst-case overshoot, measured at ~5 MiB from ~156 KiB
debug frames. A release frame is about a tenth of that: on the 256 MiB main stack a release
build reaches 40 556 levels of plain sub recursion, 17 538 of method recursion and 14 102 of a
recursion through a `.map` closure, i.e. 6-17 KiB per Raku call level, so one interval overshoots
well under 1 MiB.

So the tiers and the guardable floor (`native_stack::MIN_GUARDABLE_STACK_BYTES`) depend on the
build profile:

| build | `STACK_TIERS` | smallest tier's reserve |
|---|---|---|
| debug (`debug_assertions`) | 256, 64, 32 MiB | 8 MiB |
| release | 256, 64, 32, 16, 8, 4 MiB | 1 MiB |

Nothing else changes: optional growth still takes only the full tier, and a `Required` thread
still takes the largest smaller tier that fits the budget and goes past it only with the
smallest. A worker on a 4 MiB stack is guarded like any other, so deep recursion there raises
`Too deep recursion` (after ~400 plain sub levels) instead of crashing. Only a thread created
after the budget is spent ever gets one.

This moves the cliff; it does not remove it. 500 parked workers now run in 0.2 s under 6 GB; about
700 still do not fit. Removing the cliff means a blocked task must stop costing a whole native
stack (growable VM stacks, or a continuation-style `await`) -- the open part of #17392.

Pinned by `t/concurrency/thread-lock/thread-pool-small-stack-tier.t`.

## 7. Amendment (2026-11-14, Accepted by the maintainer 2026-11-17): a refused task waits for a worker, and a blocked worker helps

D4 rejects a pool task when a `Required` growth is refused. ADR-17392 made each parked task cheap
in address space, but a parked task still holds an OS thread, so a thread *count* limit has the
same cliff. The ecosystem sandbox runs `ulimit -u 400` as an unprivileged user. There, Log::Dispatch's
500 `start { $ready.keep; await $starter }` tasks were refused at about 400 threads. The refused
tasks never kept their `$ready`, and the main thread's `await @ready` hung (#17392). Rakudo runs the
same program on a handful of threads.

**Decision.** A pool worker blocked in `gc::wait_until` registers as a *helper*, provided it has
stack to spare (the third rule below). The pool then changes in two ways.

1. **Growth.** When every live worker is blocked and at least one is a helper, the pool tries
   only a thread that fits the budget. It no longer goes past the budget (D2's `Required`
   exception). A thread past the budget would only eat the heap that the parked tasks need:
   under `ulimit -v`, 3000 parked `start`s used to abort with "memory allocation failed".
2. **Refusal.** When a growth that every blocked worker needs is refused, the task stays
   queued, and a process-wide flag marks the pool as starved. Today D4 rejects the task at that
   point. Now it is rejected only if the pool has **no live worker at all**. With any live
   worker, the task waits, as rakudo's bounded pool queues past `max_threads`. A starting
   worker, a running one, or one that wakes up comes back for the queue, and a helper takes it
   sooner.

Helpers poll the flag at the period their STW-aware wait already polls at (10 ms). A helper that
sees the flag leaves its wait, runs one queued task nested on its own stack, and then waits
again. The rules:

- **Only pool workers running a task help.** The main thread, and any other non-pool thread,
  never runs a task nested. In the motivating program the main thread is the one that keeps
  `$starter`, so if it ran a task that waits on `$starter`, nothing could keep it.
- **A helper helps only while no worker is running.** A running worker comes back for the
  queue by itself (D3).
- **A helper helps only with stack to spare.** Its headroom above the guard must be at least
  half of what a freshly started worker can use. Every nested task deepens its helper's stack,
  and under an address-space limit there may be no segment to grow onto (ADR-17392). A helper
  that is already deep leaves the task to a shallower one. Otherwise the nested task would die
  with "Too deep recursion" before doing anything.
- **While a helper runs a task, the pool counts it running, not blocked, and not as a
  helper.** A helper buried under a nested task polls nothing, so counting it would stop growth
  that nobody else can stand in for. Its blocking depth restarts at zero, so the nested task's own waits are counted, and may help in turn, like any
  task's.
- **The task-boundary GC reset is not run for a nested task** (`drop_thread_local_gc_state`).
  It would drop the state of the task the helper is still inside.

**Why it is only a last resort.** A nested task delays its helper: the helper's own task resumes
only after the nested one returns. So a nested task that waits for something only its helper's
continuation produces cannot finish. Without helping, that task would not have run at all, so the
trade is a possible stall in place of a certain failure, and only after the OS has refused a
thread. The wasm build already runs every wait this way (`wait_until` pumps its cooperative
scheduler), which is also the evidence that task closures nest. A blocked task that costs no thread
at all remains ADR-15967 §4.2's stackful-task direction, which this amendment does not decide.

The limit is not enforced for root and counts every thread its user owns, so it cannot be
tested by setting the limit. `MUTSU_USER_THREAD_LIMIT=N` injects it instead, the same way
`MUTSU_REFUSE_SERVICE_THREADS` does for service threads. It refuses a user-code thread with
`EAGAIN` once `N` are alive. It can only refuse more than the OS would.

Pinned by `t/concurrency/thread-lock/pool-helps-refused-thread.t`.

## 8. Refinement (2026-12-07, #20383): optional growth leaves room for runnable tasks

The D1 half-limit budget covers every user-thread stack and growable segment.
It was too large as an allowance for *optional pool growth*. A debug worker
under `ulimit -v 1500000` starts with a 16 MiB stack (ADR-17392), so the
budget admitted about 46 worker stacks, more than the pool's soft cap on the
measured box, while 3,000 parked `start` tasks resumed together.
The tasks' saved frames and interpreter contexts still need heap space.
The process reached the parked point at about 0.7 GB of virtual size with only
6-7 threads, then aborted on a four-byte allocation during the resume burst.

Optional growth now reserves against **half the D1 budget**, one quarter of
the soft address-space limit by default. Required threads and stack segments
still use D1's half-limit budget, and a user-supplied
`MUTSU_STACK_BUDGET_MB` remains the budget for both paths. With the equivalent
375 MiB optional limit, the same debug binary completed the 3,000 tasks at
about 1.10 GB peak virtual size and 26 threads. The existing assertion 2 in
`t/concurrency/parked-await-releases-worker.t` checks the whole park/resume
cycle under the limit.
