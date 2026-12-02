# ADR-17790: A parked `await` releases its worker by suspending heap-resumable frames, grown outward from the `start` body

- **Status**: Accepted (maintainer decision 2026-12-01, on #19796). §5's mechanism for stages 2 and
  3 is refined by [ADR-19820](19820-await-parking-stages-2-and-3.md)
- **Deciders**: tokuhirom, Claude
- **Context**: [#17790](https://github.com/tokuhirom/mutsu/issues/17790) (3000 parked `start`s
  under `ulimit -v 1500000` abort), [#19504](https://github.com/tokuhirom/mutsu/issues/19504) (the
  1.0 re-evaluation of ADR-0020's blocking `await`).
- **Would supersede**: the blocking-`await` half of [ADR-0020](0020-shared-worker-pool.md) §3
  (fork (a)), and the mechanism choice of
  [ADR-15967](15967-start-blocks-submission-order.md) §4.2 ("stackful tasks"), *for the frames
  this ADR makes resumable*. Everything outside them keeps blocking exactly as today.
- **Amends, if accepted at stage 3**: [ADR-0100](0100-deep-recursion-raises-on-native-stack-headroom.md)
  (Raku-to-Raku recursion becomes heap-bounded, with a catchable cap).
- **Keeps**: [ADR-0105](0105-promise-resolution-dispatches-through-the-promise-scheduler.md)
  D1-D4 and §9, [ADR-0123](0123-bounded-user-thread-stack-reservations.md) (budget, §7 helping),
  [ADR-17392](17392-user-thread-stacks-grow-in-segments.md),
  [ADR-11617](11617-worker-exit-hands-over-to-the-main-thread.md),
  [ADR-11502](11502-nqp-async-ops-on-a-blocking-queue.md),
  [ADR-12814](12814-concurrency-memory-safety-follows-rakudo.md),
  [ADR-17216](17216-one-program-world-shared-by-every-thread.md),
  [ADR-16595](16595-threads-reach-lexicals-through-their-captured-cells.md).

## 1. Context

### 1.1 The gap

mutsu runs a Raku call as a Rust call (ADR-0100): the call op's handler, signature binding and
the callee's `run_range` are native frames, and so are the bodies of loops, `try`, `given` and
`do` blocks (36 nested `run_range` sites in 17 files), and every closure that a builtin calls back
(`map`, `sort`, `Lock.protect`, a Supply's `whenever`; about 450 Rust-to-Raku call sites). So
`await` on an unresolved promise can only block its OS thread
(`SharedPromise::wait` → `gc::wait_until`, `src/value/promise_await.rs`). A parked `start` costs a
thread and a native stack, and the number of parked tasks is bounded by
`threads × tasks nested per helper stack` (ADR-0123 §7).

ADR-17392 made each parked thread cheap in address space (a 2 MiB release stack under a limit,
growing in segments) and ADR-0123 §7 lets a blocked worker run a refused task nested on its own
stack. Those moved the cliff; they did not remove it, and §7's nesting can stall when the nested
task waits for its helper's own continuation.

### 1.2 Measurements (2026-12-01, this container: 4 cores, release builds)

The #17790 reproducer: N `start { $ready.keep; await $starter; $id }`, then count the process's
footprint at the point where all N are parked (`tmp/parked-footprint.raku`, reading
`/proc/self/status` and `/proc/self/smaps`).

| Build, limit | N | OS threads | VmSize | VmRSS | worker stacks touched (Rss) | Result |
|---|---:|---:|---:|---:|---:|---|
| mutsu, none | 1 | 4 | 0.83 GB | 56 MB | 0.4 MB | completes |
| mutsu, none | 300 | 303 | 81 GB | 130 MB | 35 MB | completes |
| mutsu, none | 1000 | 1003 | 265 GB | 293 MB | 116 MB | completes |
| mutsu, `ulimit -v 1500000` | 300 | 304 | 1.23 GB | 130 MB | 36 MB | completes |
| mutsu, `ulimit -v 1500000` | 1000 | 369 | 1.45 GB | 224 MB | 100 MB | completes (ADR-0123 §7 helpers nest the rest) |
| mutsu, `ulimit -v 1500000` | 3000 | - | - | - | - | never reaches the parked point (timeout 60 s; #19504 saw a SIGABRT) |
| rakudo, none | 3000 | 16 | 1.38 GB | 794 MB | - | completes |
| rakudo, `ulimit -v 1500000` | 3000 | 13 | 1.35 GB | 766 MB | - | completes |

Per parked task, from the unlimited N=1 to N=1000 slope: **one OS thread, about 116 KiB of
touched native stack, about 121 KiB of other heap** (the task's execution context, promise and
closure), and a whole stack *reservation* of address space (256 MiB without a limit, 2 MiB under
one). Rakudo's parked task is about 187 KiB of RSS and no thread.

Under the 1.5 GB limit the limiter is **address space, not memory**: at N=1000 mutsu has 1.45 GB
reserved but only 224 MB resident. The reservations (one stack per parked thread, plus the
runtime's fixed ~0.8 GB) run out long before the pages do.

Static survey of where `await` sits relative to `start` (brace-matched, comments stripped; a
heuristic, so the counts are approximate):

| Corpus | files | files with `await` | files with an `await` lexically in a `start {}` | such `await`s at the body's top level | inside a nested block | `await`s outside any `start {}` |
|---|---:|---:|---:|---:|---:|---:|
| `roast/` | 1637 | 61 | 8 | 24 | 4 | 260 |
| `t/` | 13311 | 483 | 40 | 75 | 12 | 1380 |
| `modules/` (vendored batteries) | 231 | 10 | 2 | 3 | 0 | 23 |
| `vendor/zef` | 32 | 5 | 0 | 0 | 0 | 5 |

Two readings:

- Where the `await` is lexically inside the `start` body, it is mostly at the body's own top
  level (about 85%), the shape of #17790 and Log::Dispatch. A design that only makes the `start`
  body's own frame resumable covers those.
- Most `await`s are elsewhere: on the main thread (where blocking is correct and is what rakudo
  does too), or in a sub, method or callback that some pool task calls. Real servers are the
  second kind: Cro awaits `request.body` inside a route handler that its Supply pipeline invokes
  (`modules/Cro-HTTP/lib/Cro/HTTP/Router.rakumod:912`). Covering them needs suspension *through*
  calls, and through the native Supply machinery that calls a `whenever`.

### 1.3 How rakudo does it

From rakudo's `ThreadPoolScheduler` and `Awaiter` sources and MoarVM's continuation ops (as
documented and as read, not measured here):

- `await` calls `$*AWAITER.await($awaitable)`. Off the pool (the main thread, a `Thread.start`
  thread) the awaiter is a `BlockingAwaiter`: a lock and a condition variable, like mutsu's.
- A pool worker runs each task inside `nqp::continuationreset(THREAD_POOL_PROMPT, ...)`, and its
  awaiter is the pool's. On an unresolved handle (`$handle.already` false) it calls
  `nqp::continuationcontrol(0, THREAD_POOL_PROMPT, -> \k { ... })`: MoarVM cuts the frames between
  the reset and the control into a one-shot continuation `k`. MoarVM frames are heap objects, so
  that is a pointer splice, not a copy. The closure subscribes to the handle; on resolution the
  subscriber pushes `{ nqp::continuationinvoke(k, ...) }` onto the scheduler's queue. Any worker
  may take it, so a task can resume on a different thread from the one it parked on.
- Where frames cannot be captured, the awaiter blocks instead. That is the case where native code
  sits between the reset and the control (a NativeCall callback, a nested run loop) and, as far
  as can be read from the source, where the worker holds an OS-level `Lock` (resuming elsewhere
  would release it from the wrong thread). So rakudo's non-blocking `await` is itself partial,
  with a blocking fallback at its *continuation barriers*.
- The pool is bounded (`max_threads`) and grown by a supervisor tick. `sleep`, `Lock` and a
  `Channel` receive hold the worker. ADR-0105 §2 showed that the continuation is not what orders
  promise resolution in rakudo.

Measured with the same probe (rakudo 2026.11, same container): N=3000 completes on 13-16 OS
threads, with or without `ulimit -v 1500000`, at about 187 KiB of RSS per parked task (VmRSS
233 MB at N=1 and 794 MB at N=3000).

## 2. What any design must preserve

These are the gates every candidate is judged by, and the tests each stage adds:

1. **Semantics**: ADR-0105's ordering (D2: resolution dispatches every subscriber through the
   promise's scheduler, and §9's late-awaiter rendezvous with the keeper) and D3/D4. A broken
   promise rethrows at the `await` site, inside the task's `CATCH`/`LEAVE`. `$*` dynamics, `$/`,
   `$!` and the output target are those of the task, whichever thread resumes it.
2. **GC**: a parked task is either a frozen native stack (its `Value`s keep their reference
   counts) or heap data. In both cases the Bacon-Rajan collector needs no stack scan, because
   external references *are* the counts. A heap continuation must still be visited by the cycle
   collector, or a task that is the only holder of the promise it awaits leaks (no unsafety, but
   rakudo collects it). STW quiescence counts threads; a parked task that holds no thread cannot
   delay it.
3. **Memory safety** (ADR-12814 §2.1): mutsu's own sharing stays sound unconditionally; no new
   `unsafe impl Send/Sync`; every `unsafe` block carries a `// SAFETY:` argument.
4. **Bounded recursion** (ADR-0100, `docs/security.md`): deep recursion still raises a catchable
   exception, on a task stack or a heap frame chain.
5. **Fallback, never regression**: wherever a candidate cannot suspend, `await` blocks exactly as
   today (pool growth, ADR-0123 §7 helping). No stage may turn a passing program into a hanging
   one.
6. **Fast path**: N=300 nested `await` runs in 0.19 s on mutsu and 0.61 s on rakudo (#19504). The
   call path and the already-resolved `await` must not get slower in the bench series.

## 3. Candidates

### (a) A resumable VM: interpreter frames on a heap frame chain

`await` on an unresolved promise in a pool task *returns* a suspend signal up through the
interpreter, instead of blocking. Each frame between the `await` and the task's root saves its
state into a heap continuation (ip, locals, operand stack, env, open loop and handler records)
and returns. The task's `Interpreter` (or, after #10779, its small execution context) moves into
the continuation, and the worker takes the next task. A resolution pushes "resume `k`" onto the
pool queue through the promise's scheduler, as rakudo does, and any worker re-enters the frames
from the saved state.

That only works for frames that *can* save their state, so the VM has to stop keeping it in Rust
locals. In full, that means Raku-to-Raku calls stop recursing natively: the call op pushes a
heap frame and the run loop continues in it (a trampoline). The work each call entry point does
before and after the callee (binding, wrappers, `LEAVE`/`KEEP`/`UNDO`, return checks, `callsame`)
splits into an *enter* half and a *leave record* that the loop runs on return. Loops and
`try`/`CATCH` become records in the frame (handler tables, as in MoarVM), not nested `run_range`
calls. Every frame that still keeps state in Rust (a builtin that calls a closure, a JIT chunk's
call shim, a NativeCall callback, the native Supply machinery) is a **continuation barrier**: an
`await` below it blocks, exactly as MoarVM's barriers make rakudo block.

- **Pros**:
  - No `unsafe` at all; it is ordinary Rust data.
  - The continuation is data made of `Value`s, which are `Send`. So it resumes on *any* worker,
    with no pinning and no stranding (§3(b)), which is rakudo's model.
  - A parked task costs its frames (a few KiB) plus its execution context. It reserves no address
    space, so tens of thousands of parked tasks fit on a handful of threads.
  - The same mechanism makes Raku-to-Raku recursion heap-bounded (ADR-0100's "only design that
    would match rakudo"). It also gives `gather`/`take` suspension through calls, so the
    special-purpose `GatherCoroutineState`/`for_loop_resume` machinery (ADR-11678) can be retired
    into it, unifying a dual mechanism.
  - It works on wasm32, which has no stack switching. There, the cooperative scheduler's
    nesting `wait_until` could become a real suspension.
  - Each frame kind can be converted separately, and every unconverted one is just a barrier, so
    it lands incrementally (§5).
- **Cons**:
  - It is the largest change. In full, it is the call path of the VM (the ten call boundaries of
    ADR-17392 D2, the enter/leave split) and the in-frame conversion of every nested `run_range`
    construct.
  - The coverage of real servers (Cro: an `await` in a handler that the Supply pipeline calls)
    arrives last, because it needs the callback sites to be converted, not only the call path.
  - The call path is the hottest code in the VM. A trampoline can be as fast as recursion, but
    that must be measured per slice (gate 6).
  - The JIT: a chunk that contains an `await` must end at it (the `await` becomes a chunk
    boundary, so suspension happens at an interpreter instruction boundary, and no deopt is
    needed; ADR-0004 §2.3 stays). A call *from* a chunk is a barrier until the call shims return
    a call request to the trampoline instead of recursing.
- **Cost**: stage 1 (§5) is about the size of the `gather` coroutine. Stage 3 is a VM-scale
  refactor: weeks of agent work over many PRs, each one gated by roast.
- **Risk to semantics**: low per stage, because of the barrier fallback. The real risk is the
  enter/leave split of the call path (phaser order, wrappers, `callsame`/`nextwith`), which roast
  `S04-phasers`, `S06-*` and `S12-methods` cover densely.
- **Native stacks / NativeCall / ADR-0100**: native stacks stay for barriers, the JIT, regex and
  NativeCall, with ADR-0100/17392 unchanged there. A NativeCall callback is always a barrier. Once
  stage 3 lands, the heap chain needs its own catchable cap (a frame count, or bytes against a
  budget) to keep gate 4.

### (b) Stackful coroutines: each task on its own small stack, switched at `await`

ADR-15967 §4.2's direction. Each pool task runs on a separately mapped stack (a guard page,
small, growing by ADR-17392 segments). On an unresolved `await`, the worker switches back to its
scheduler stack and runs another task; a resolution marks the task runnable on *its* worker, which
switches back into it. The native frames stay as they are.

- **Pros**:
  - Covers every depth and every construct at once: calls, loops, `try`, closures called from
    builtins, JIT frames and the Supply machinery, with no per-construct work.
  - The interpreter's call path and the JIT do not change.
- **Cons**:
  - **`unsafe` is inherent.** The switch is hand-written assembly per target. Through a crate
    (`corosensei`, which has a safe API, guard-paged stacks, and panic propagation), mutsu's own
    `unsafe` could stay at about 0-3 blocks. But soundness then rests on invariants the type
    system does not check, and the crate's per-architecture assembly joins the trusted base, as
    `stacker`/`psm` did in ADR-17392. It is no-go on wasm32.
  - **Switch-safety discipline.** Nothing may be held across a switch that another task on the
    same thread can touch:
    - A `RefCell` borrow of a thread-local (mutsu has 215 `thread_local!`s) makes the next task
      panic.
    - An `RwLock`/`Mutex` guard deadlocks the next task that re-acquires it on the same thread.
      `src/runtime/lock_reentry.rs`'s debug detector keys "this thread already holds it" by
      thread, so it would misfire under coroutines.
    - Every thread-local that is really task-scoped has to be swapped at the switch, and found by
      audit first: the ADR-0100 floor (`STACK_FLOOR`, `SEGMENTS_LEFT`), the GC's task-boundary
      state (`drop_thread_local_gc_state`), the ADR-0105 rendezvous `BORROWED` list, the output
      capture target.

    A missed one is a flaky crash, not a compile error. That is exactly AGENTS.md's definition of
    risk.
  - **Pinning.** A native stack holds thread-affine Rust state (thread-local references,
    non-`Send` locals), so a parked coroutine can only resume on the worker that parked it (the
    reason the crate's `Coroutine` is not `Send`). That worker may be blocked in `sleep`, a
    `Lock`, `Channel.receive`, a NativeCall or a fallback blocking `await`. Then its parked tasks
    are stranded, and if the blocking task waits for one of them, it deadlocks. Rakudo cannot
    deadlock that way, because its continuations resume anywhere. The cure is to make every
    pool-side wait a switch point, which needs the same discipline again.
  - **Memory**: a parked task keeps the stack pages it touched (about 116 KiB at the `await` of the reproducer, §1.2), and its
    *reservation* counts against `RLIMIT_AS`. For N=3000 under 1.5 GB, the reservation has to be
    at most about 250 KiB (ADR-0123's half-limit budget / 3000). That is below ADR-17392's 2 MiB
    release floor, whose 1 MiB reserve covers a 32-call check interval (ADR-0100 point 3). So task
    stacks need a denser check, or a smaller interval on them.
- **Cost**: smaller than (a) for the switch itself, plus the thread-local audit, the stack-bound
  bookkeeping, and the pinning-safe wait points. A prototype is the only way to size the audit.
- **Risk to semantics**: hidden. Ordering and exceptions are unchanged; the hazards are crashes
  and deadlocks under interleavings that tests reach only by chance.

### (c) A restricted lowering: suspend only the `start` body's own frame

When the `await` executes in the `start` body's own frame (not under a nested `run_range`, a
call, or a callback), save that frame (ip, locals, stack, env) and park it, as the `gather`
coroutine already does for `take` (signal-unwind to the frame's root, resume from saved state).
Anywhere else, block as today.

- **Pros**: no `unsafe`; small, because it reuses the `gather` pattern; it covers the #17790
  reproducer and Log::Dispatch (`start { $ready.keep; await $starter; ... }`) and about 85% of
  the lexically-in-`start` `await`s in §1.2.
- **Cons**: on its own, it is a second special-purpose resumable mechanism next to `gather`'s, the
  shape ADR-17392 §4 rejected as "several times the work for a narrower result". It covers no
  `await` in a sub, a `try` or a loop body, and none in a Cro-style handler.
- **Cost**: small, roughly the `gather` coroutine's size.
- **Risk**: low (fallback).

It is not a separate destination. It is the first slice of (a): (a)'s frame record *is* (c)'s
saved state, generalized. Adopted as stage 1 of (a), it is not a dead end.

### (d) Keep blocking, bound it better

Shrink what a parked thread costs further: a denser stack check on pool workers so their initial
stack can be 256 KiB instead of 2 MiB, a smaller per-task execution context (#10779), and a
tighter malloc arena cap.

- **Pros**: no semantic change; small; it can make the 1.5 GB/3000 reproducer pass if the
  measured limiter is the stack reservation (§1.2: it is, the reservations exhaust the limit at about 1.45 GB with 224 MB resident).
- **Cons**: it is still one OS thread per parked task. `ulimit -u` (the ecosystem sandbox runs
  400) still forces ADR-0123 §7's nesting, with its stall shape. The cliff moves again (roughly
  `limit / 256 KiB`), and scheduling 3000 threads costs the kernel what rakudo's 13 do not.
- **Cost / risk**: small / low. It is a stopgap, not an answer.

### Rejected outright

- **Helping without stack switching, made more aggressive** (ADR-15967 §8, ADR-0123 §7's last
  resort): the buried frame cannot resume until the nested task returns.
- **Migrating native stacks between threads** (unpinned stackful): unsound with thread-locals and
  non-`Send` locals on the stack; it would need `unsafe impl Send`, which the rules forbid.
- **An async-Rust rewrite of the VM** (`async fn` everywhere): the same scope as (a), with an
  executor dependency, and recursion in `async fn` needs boxing at every call.

## 4. Comparison

| | (a) heap frames | (b) stackful | (c) top frame only | (d) bound better |
|---|---|---|---|---|
| Parked task costs a thread | no (resumed frames) | no | no (in its scope) | yes |
| Coverage | grows by stage: body → calls → callbacks | everything except NativeCall callbacks | `start` body's own frame | n/a |
| `unsafe` in mutsu | none | ~0-3 blocks + a switching crate's asm | none | none |
| Resume on any worker | yes | no (pinned; stranding hazard) | yes | n/a |
| Memory per parked task | frames + context (KiB) | touched stack + reservation | frame + context | thread + stack |
| JIT | `await` ends a chunk; JIT calls are barriers until shims return | unchanged | `await` ends a chunk | unchanged |
| GC | continuation must be cycle-visited | parked stack holds counts; task-local GC state swapped | as (a) | unchanged |
| Deep recursion (ADR-0100) | heap-bounded for Raku calls (needs a cap) | per-task floor and segments, denser check | unchanged | denser check |
| wasm32 | works | impossible | works | n/a |
| Failure mode of a bug | wrong resume state: deterministic and testable | crash/deadlock under rare interleavings | as (a) | none new |
| Size | large, staged | medium + audit of unknown size | small | small |

## 5. Recommendation: (a), staged from (c) outward

**Adopt (a), and start it with (c)'s scope as stage 1.** The reasons:

- it is safe Rust throughout, which the maintainer prefers;
- its continuations are `Send` data, which resume on any worker as rakudo's do, so it adds no
  pinning deadlock;
- its failures are deterministic resume-state bugs that roast catches, not interleaving-dependent
  crashes;
- every stage lands behind the blocking fallback.

Taking (b) would buy coverage sooner at the price of an `unsafe` trusted base and a class of
hazards (switch-held borrows, task-scoped thread-locals, pinning) that tests find only by chance.
That is the risk AGENTS.md's design judgment section tells us to avoid.

This supersedes ADR-15967 §4.2's mechanism choice. §4.2 chose stackful tasks to avoid "a rewrite
of the VM into heap frames". The staging below changes that premise: the rewrite does not have to
be done at once, and its first stage is the size of the `gather` coroutine.

Each stage is one or more PRs, and each is landable alone:

- **Stage 0: the seam, no behaviour change.**
  - `await` in a pool task consults a *suspendability* check: it is in a resumable region, the
    task holds no `Lock` (a per-task held-lock count), and no barrier frame is live. Today the
    check always says "block".
  - The pool learns a "resume continuation" task kind, scheduled through the promise's scheduler
    (ADR-0105 D2), including §9's keeper rendezvous (`wait_for_keeper` defers the resume instead
    of the thread).
  - The JIT ends a chunk at an `await`.
  - The tests: the #17790 reproducer as a `t/concurrency/` test (N=3000 under
    `MUTSU_USER_THREAD_LIMIT`, plus the `ulimit -v` shape where the harness allows it), marked
    TODO.
- **Stage 1: the `start` body's own frame (candidate (c)).**
  - An `await` executed at the body's top level suspends. The continuation holds the frame and
    the task's execution context, is visited by the cycle collector, and re-installs the task's
    dynamics, `$/`/`$!` and output target on resume.
  - Makes pass: the #17790 reproducer at N=3000 under `ulimit -v 1500000` and under a 20-thread
    `MUTSU_USER_THREAD_LIMIT`; Log::Dispatch's `t/` suite under the sandbox's `ulimit -u 400`
    without ADR-0123 §7's nesting; ADR-15967 §2.4's "200 × `start { await Promise.in(0.3) }`"
    probe at well under 304 threads.
  - Gate: thread count at the parked point ≤ the pool's kept-alive floor + a constant.
- **Stage 2: in-frame control constructs.**
  - Loops, `try`/`CATCH` (a handler table in the frame), `given`/`when`, `do` and scope blocks
    stop nesting `run_range`. An `await` anywhere in the body's own code suspends, and a broken
    promise rethrows into the right handler.
  - `gather`'s `for_loop_resume` is retired into the same records.
  - Makes pass: `await` inside `for`/`while`/`try` in a `start`; roast `S17-promise`,
    `S17-supply`, `S04-*` unchanged.
- **Stage 3: trampolined Raku-to-Raku calls.**
  - Sub, method and closure call ops push a heap frame; the call entry points split into
    enter/leave halves; the JIT's call shims return a call request, or stay barriers.
  - Raku recursion becomes heap-bounded, with a catchable cap (an ADR-0100 amendment).
  - Makes pass: an `await` in any Raku-called routine (the `Async::Workers` shape, nested
    `await start {}` at depth 300 on a handful of threads, the #19504 table), and recursion depth
    no longer tied to the native stack.
  - Gate: the bench series shows no call-path regression.
- **Stage 4: the callback sites, by measured `await` traffic.**
  - The Supply/`react` `whenever` dispatch first (Cro's handlers), then `Promise.then`, then the
    `map`/`grep` family. The long tail stays barriers (blocking), as MoarVM's do.
  - Makes pass: Cro request handlers that `await` without holding a thread.

Stages 0-2 do not depend on #10779: today's per-task `Interpreter` simply moves into the
continuation. But a parked task's memory is that context, so #10779's small execution context
(ADR-15967 §4.1) is what makes stage 1 scale further: at about 121 KiB per parked context (§1.2), 3000 tasks cost about 360 MB, comparable to rakudo, but 30,000 would cost 3.6 GB. Stage 3 is
cleaner on top of #10779 and should follow it.

## 6. Consequences

- `await` in a pool task no longer always blocks. A program may observe that a task resumes on
  a different `$*THREAD` after an `await`, as on rakudo. ADR-15967 §2.4's probe saw rakudo resume
  on the same thread 20/20 times, but that was the pool's affinity, not a contract.
- `sleep`, `Lock` and `Channel.receive` keep holding the worker, as on rakudo. `Lock::Async` and
  `react` are the natural next suspension points, out of this ADR's scope.
- ADR-0123 §7's nesting stays as the fallback for barrier-bound awaits; it is exercised less as
  stages land.
- A parked continuation that nothing can resume is collected (gate 2) without running its
  `LEAVE`, as on rakudo.

## 7. Decision (maintainer, 2026-12-01, on #19796)

1. **Candidate (a), the staged resumable VM with heap frames, is adopted**, staged as in §5. It
   supersedes ADR-15967 §4.2's mechanism choice (stackful tasks) and the blocking-`await` half of
   ADR-0020 §3 for every frame a stage makes resumable.
2. **Stage 1 may land before stage 3 is designed in detail.** Stage 1's continuation record is
   internal; if stage 3's frame layout reshapes it, stage 3 changes it.
3. **The stopgap (d) is declined.** The cliff it moves is removed by stage 1 for the
   `start`-body shape, and a denser stack check on every pool worker would tax every program to
   postpone a limit that the adopted design removes.

### Rejected alternatives

- **(b) stackful coroutines**: rejected. The context switch makes `unsafe` (a switching crate's
  per-architecture assembly) part of the trusted base. Its soundness rests on invariants the type
  system does not check: no `RefCell` borrow or lock guard live across a switch, and every
  task-scoped thread-local swapped. A missed one is an interleaving-dependent crash or deadlock,
  not a test failure. Pinned tasks also add a deadlock shape rakudo does not have (§3(b)).
- **(d) keep blocking and bound it better**: rejected as above. It stays one OS thread per parked
  task, and `ulimit -u` still forces ADR-0123 §7's nesting.
- **(c) as a standalone mechanism**: not adopted on its own; it is stage 1 of (a).
