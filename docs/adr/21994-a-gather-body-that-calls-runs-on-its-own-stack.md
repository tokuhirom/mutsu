# ADR-21994: A gather body that makes calls runs on a stack of its own

- **Status**: Proposed
- **Date**: 2026-12-13
- **Deciders**: tokuhirom, Claude
- **Issue**: [#21994](https://github.com/tokuhirom/mutsu/issues/21994) (REA dist Coro::Simple
  `t/fibonacci.t`, part of #21827)
- **Related**: [ADR-11678](11678-gather-is-a-deferred-seq-source.md) (a gather is a deferred
  `SeqSource` over the `LazyList` coroutine; this ADR changes how that coroutine suspends, not
  where it lives), [ADR-16595](16595-threads-reach-lexicals-through-their-captured-cells.md) (a
  forked interpreter reaches the lexicals it shares through their captured cells; the body's
  fork relies on it), [ADR-0013](0013-container-interior-mutability-cellvalue.md) (the precedent
  for making an aliased write sound under Stacked Borrows instead of arguing it away),
  [ADR-0001](0001-gc-strategy-and-phasing.md) (refcount plus cycle collector),
  [ADR-0100](0100-deep-recursion-raises-on-native-stack-headroom.md) and
  [ADR-17392](17392-user-thread-stacks-grow-in-segments.md) (the per-thread native stack floor,
  which a stack switch has to carry), #20844 / #20854 (the furthest the current model goes)

## 1. Context

### 1.1 The divergence

A `take` suspends a rakudo gather wherever it runs, because rakudo resumes the body through a
continuation (`nqp::continuationcontrol`). In mutsu, a `take` that runs in a routine called by
the body does not suspend the gather. The callee runs to completion and its takes are buffered.
All outputs below were measured on 2026-12-13 with rakudo 2026.11 and mutsu main `aa513c95`.

```raku
sub f { for 1..* { take $_ } }
say (gather { f() })[^3];
```

rakudo prints `(1 2 3)`. mutsu dies with `memory allocation of 1073741824 bytes failed`.

```raku
sub f { take 1; note "after1"; take 2; note "after2" }
my $g = gather { f() };
say $g[0];
```

rakudo prints `1` only. mutsu prints `after1` and `after2`, then `1`.

```raku
sub d { take 1; die "boom" }
my $e = gather { d() };
say $e[0];
say (try { $e[1]; "no" }) // "caught: $!";
```

rakudo prints `1`, then `caught: boom`: the exception belongs to the pull that reaches it. mutsu
dies with `boom` on the first pull, before it prints anything.

Coro::Simple hits this. Its `coro` wraps the user's sub as `gather { block |@params }`, and the
test's sub loops over `(1, 1, *+* ... *)`. Any library that builds generators out of subs
(`sub producer { ... take ... }`, called from a `gather`) has the same problem.

### 1.2 Why the current model cannot do it

A bounded pull (`fill_lazy_list_vm_n` in `src/vm/vm_helpers_lazy_pull.rs`) runs the gather body's
compiled code inline, on the puller's interpreter and stack. It saves the puller's env, locals
frame, value stack, upvalues and state scope, and restores them afterwards. When the take limit is
reached, the body unwinds with `LAZY_GATHER_TAKE_LIMIT_SIGNAL`, and `GatherCoroutineState`
(`src/value/mod.rs`) records what is needed to re-enter **the body's own frame**: `ip`, `locals`,
`stack`, `env`, given scopes and a `for` loop's resume position.

Nothing records how to re-enter a frame below the body. The callee's `run_compiled` lives on the
Rust stack, and unwinding to the body's frame pops it, along with its locals, its
`routine_stack` entry and its env overlay. So a take in a callee can only set
`gather_suspend_pending`, which the body's frame acts on after the callee returns. #20854 made a
loop **in the body** stop at its iteration boundary when the take is in a callee. That is as far
as a snapshot of one frame goes.

### 1.3 Dynamic variables resolve in the current puller

A gather body's dynamic-variable lookups that its own frames do not answer go to **whoever is
pulling now**, not to the scope that created the gather:

```raku
my $*X = 1;
my $g = gather { take $*X; take $*X; take $*X };
say $g[0];                          # 1
sub q { my $*X = 3; $g[1] }
say q();                            # 3
```

The same holds when the take is in a callee of the body. Any design has to keep this, and a
design that resumes a suspended callee has to apply it to the callee's lookups too.

## 2. Decision

### 2.1 A gather body that makes calls runs as a stackful coroutine on a fork

When the first pull of a gather starts its body, and the body's compiled code may reach a call
(§2.6), the body runs:

- on a **coroutine stack** of its own (the `corosensei` crate, 0.3; a safe API over an mmap'd
  stack with a guard page; x86_64, aarch64, arm, riscv64 and loongarch64 on Linux, macOS and
  Windows), and
- on a **forked interpreter**: the fork that a `start` block or a promise callback gets
  (`fork_for_callback`, i.e. `spawn_clone`), owned by the coroutine.

A `take` at any depth, when it reaches the pull's limit, **yields** the taken values to the
puller. The next pull resumes the coroutine where it stopped, with every Rust and Raku frame
between the body and the take intact. When the body returns, the coroutine finishes and the
gather is exhausted, as today. An exception that leaves the body is the coroutine's return value
and is raised by the pull that reached it, so `$e[0]` above is `1` and `$e[1]` throws a
catchable `boom`.

`corosensei` is a platform layer, which the dependency policy in `Cargo.toml` allows under (b). It
goes under the `native` feature, like `stacker`. `stacker` can grow a stack, but it cannot switch
away from one and back.

### 2.2 Why a fork: mutsu adds no `unsafe` code

The body never touches the puller's `Interpreter`, and the puller never touches the body's. They
exchange only values: the resume input carries the pull's limit and the puller's dynamic scope
(§2.4), and the yield output carries the taken values or the final `Result`. So no `&mut` is
aliased across a switch, mutsu adds no `unsafe` block, and the AGENTS.md rule against breaking
memory safety needs no exception. The only unsafe code is inside `corosensei`, behind its safe
API.

The gather body is compiled as a closure with the same capture analysis as a `start` block body,
so its outer lexicals are captured cells. The fork shares what a `start` block shares (ADR-16595): a lexical the body writes and the
puller reads lives in its declaration-site cell, which both hold, and the registries, GC heap,
module state and I/O handles are shared tables. `start { $x = 5 }` writing an outer `$x` already
works through the same fork. So the puller sees the body's side effects on shared lexicals
exactly as it sees them from a `start` block.

### 2.3 The native stack floor moves with the stack

`native_stack` keeps a thread-local `STACK_FLOOR` and `SEGMENTS_LEFT` (ADR-0100, ADR-17392). Each
switch saves the current thread's values and installs the target stack's (plain `Cell` writes),
so the deep-recursion guard on a coroutine stack measures that stack. A coroutine stack is sized
like a segment (`SEGMENT_BYTES`) and reserved through `stack_budget`, so a body that recurses
deeply gets the usual "Too deep recursion" error, and may grow onto segments from there as a
thread does.

### 2.4 Dynamic lookups fall through to the current puller

The fork's dynamic-variable stack holds only the body's own `my $*X` declarations. Each resume
installs the **current** puller's dynamic scope beneath them, for the duration of that resume, so
a lookup that the body's frames (or a resumed callee's frames) do not answer goes to the puller
that is pulling now (§1.3). A `$*X = ...` write that resolves to the puller's variable writes the
puller's container, as a write from `start` does (ADR-16595: one container).

### 2.5 Errors, `last` and drop

- `last` and `return` out of the gather body, and exceptions, are the coroutine's
  `Result<_, RuntimeError>` and cross the switch as a value. An unlabeled `last` that leaves the
  body ends the gather and keeps the elements taken so far. It does not leave a loop around the
  gather: `for 1..3 { @a.push: (gather { take 1; last; take 2 }).elems }` gives `[1 1 1]` in
  rakudo. Snapshot mode gets this wrong today (`[]`), which #22015 tracks, so both modes
  agree once it is fixed. A Rust panic in the body is caught by
  `corosensei` and re-raised in the puller.
- An abandoned gather does **not** run the body's `LEAVE` phasers. rakudo drops the continuation
  without resuming it. With `gather { LEAVE say "body left"; f(); take 3 }`, where `f` has its own
  `LEAVE`, and only `[0]` pulled, rakudo prints neither message. mutsu prints `f left` today,
  because `f` runs to completion.
- The coroutine's Rust frames still have to be released, or the values they hold leak. Dropping a
  `corosensei` coroutine that is suspended force-unwinds its stack: a Rust unwind, not a Raku
  exception, so no Raku phaser runs, and the guards on that stack restore state of the **fork**,
  which nothing else uses. So a parked gather can be dropped wherever its last reference goes,
  including a GC sweep, without touching the puller.
- A forced unwind must reach the coroutine's base: `corosensei` aborts the process if it does not.
  mutsu has `catch_unwind` sites in the VM, and one of them on a parked stack would swallow the
  unwind. Each such site that can run Raku code re-raises `corosensei`'s forced-unwind payload with
  `resume_unwind` instead of turning it into a Raku error. The slice that adds the coroutine audits
  every site and adds a test that drops a gather parked under each kind of site it found.
- A parked coroutine is `!Send`, and a `LazyList` is shared across threads, so the coroutine does not
  live in the `LazyList`. It lives in a per-thread table, and the `LazyList`'s coroutine state holds
  only its id and the owning thread. When the `LazyList` is dropped on the owning thread, the table
  entry is dropped at once. On another thread, the id goes on the owner's queue, which the owner
  drains where it serves resume requests (§2.8): its blocking choke points, its safe points, and
  a pool worker's idle loop, which drains the queue before it parks. When a thread ends, its table
  is dropped with it.

### 2.6 Which gathers use it

Snapshot mode stays the path for a body whose takes can only be in its own frame. That is the
common case, and it is benchmarked (#19680). The compiler marks a gather body as **stackful** when
its compiled code contains an op that can run user code it does not see:

- a sub or method call, except a built-in operator compiled inline;
- a closure invocation;
- a built-in that runs a callback (`map`, `grep`, `sort` with a comparator, ...).

Built-in operators and inline ops do not count. A body without such an op cannot reach a take in a
callee, and it keeps the inline pull at today's cost.

Bodies that make calls but never take in a callee also go stackful. They pay a fork and a
coroutine stack per gather, and a switch per pull. Two measures keep that cheap:

- Stacks come from a per-thread pool. A finished or dropped coroutine returns its stack, so a
  `gather` in a loop does not mmap a stack each time.
- A pull that the cache already satisfies does not switch.

The first slice measures the fork (`spawn_clone` is O(e) in the env entries it copies) and the
switch with `scripts/bench-det.sh`, on the gather benchmarks and on the whole suite. It also adds a
micro-benchmark that creates and drains a small gather with a method call in its body, in a loop,
which is the worst case for the fork. The slice lands only if no bench-det benchmark is more than
1% worse, and it reports the micro-benchmark against today's snapshot mode and against rakudo. If the fork shows up, the marking narrows (for example, to
calls the compiler cannot resolve to a routine whose body contains no `take` and no call), or the
fork copies less. The ADR does not fix that narrowing up front.

### 2.7 Builds without the stack switch

The wasm32 build (playground, npm package) and a build without `native` have no `corosensei`. They
keep snapshot mode for every gather, which is today's behavior there. The divergence in §1.1 then
remains in those builds only. It goes into `docs/rakudo-divergences.md` as a build-specific row.

### 2.8 Threads: a pull from another thread is resumed on the owning thread

A gather that is read from several threads must keep working, as it does today in both rakudo and
mutsu:

```raku
sub f { take 1; take 2 }
my $g = gather { f() };
say (await start { $g[0] }), " ", $g[1];     # rakudo and mutsu today: 1 2
```

Here the worker's pull starts the coroutine and parks it on the worker's thread, and the main
thread reads the next element. The same shape appears when a gather feeds `hyper`/`race`,
`Supply.from-list(gather ...)`, or a Promise chain that reads more of a gather in each `.then`.

A parked coroutine cannot move to another thread: its stack holds `!Send` state, and making it
`Send` would need an `unsafe impl Send`, which AGENTS.md bans without the user's approval. So the
coroutine stays on the thread that started it (its **owner**), and a pull from any other thread is
a **resume request** to the owner:

1. The requesting thread posts the request (the gather's id and the pull's limit) on the owner's
   request queue and blocks on its reply in `gc::wait_until`, like any other mutsu wait. The
   puller's dynamic scope travels with the request (§2.4), as values.
2. The owner serves its queue only at points where running a resumed body cannot break what the
   owner is in the middle of:
   - **inside `gc::wait_until`**, the condvar wait that `await`, a channel receive and a lock
     acquisition go through, which already re-checks its condition every 10 ms and is where a
     blocked worker helps run queued tasks (ADR-0123 §7). A request wakes the waiter. It serves the
     request between two checks, then goes back to waiting;
   - in a pool worker's **idle loop**, before it parks.

   `gc::block_quiescent` is not a serving point. It runs one blocking OS operation (a join, a
   `sleep`) with the thread counted quiescent, and that operation cannot be interrupted to run
   code. Running Raku code there would also mean mutating the `Gc` graph while counted quiescent,
   so it would first have to leave quiescence through the checked protocol and re-enter it after.
   Rather than add that, a request to an owner inside `block_quiescent` waits until the operation
   returns: a `sleep` delays it, and a join is covered by the deadlock scope below. The slice lists
   the `block_quiescent` sites that wait on another Raku thread and moves them to `wait_until` where
   that is needed to serve.
3. Even at a serving point, the owner defers the request while it **holds a Raku lock** (the
   per-thread hold count in `native_methods::thread_lock_count`) or is **inside a supply/react
   serialization section**. A Raku `Lock` is re-entrant per OS thread, so a body resumed on the
   owner while the owner holds a lock would enter the owner's critical section as if it were the
   owner. Serving only with no lock held keeps mutual exclusion.
   The count that decides this is the owner's own frames' count. The switch saves and restores
   the hold count with the other switch-scoped state (§2.10), so a lock that a parked body holds
   across a `take` (`$l.protect: { take ... }`) is counted in the body's state, not the owner's, and
   does not defer every later request.
4. The owner resumes the coroutine, which runs on the owner's thread until the next yield, and
   sends back the taken values or the final `Result`. The requester then continues as if it had
   pulled itself.
5. Each entry in the coroutine table is **idle** (parked) or **busy** (running). A request for a busy
   gather (the owner is serving it, or the body itself is the one waiting) is not resumed. It stays
   queued until the entry is idle again. A serving point inside a resumed body can serve another
   request, so serving nests. The stack floor and every other switch-scoped thread-local (§2.10)
   are saved and restored in LIFO order, one save per resume.

Statement boundaries were considered as a third serving point, so that a busy owner that never
waits would not starve a requester. They are left out. A statement boundary can sit inside a
critical section or a serialized section, so it would need the same checks as point 3 on every
statement, for a case (an owner busy for a long time without ever waiting, while another thread
reads its gather) that only delays the requester and does not deadlock it.

A pool worker that owns a parked coroutine does not exit after its idle grace period, so an owner
never disappears under a parked gather. When the last parked coroutine it owns is dropped or
finished, the worker may exit again.

The cases this cannot serve are an owner that waits for the requester without reaching a serving
point:

- inside a native call (NativeCall);
- inside a `block_quiescent` operation that waits on the requester (a join);
- while holding a Raku lock (point 3) or inside a serialized supply section.

A body that yields while holding a Raku lock also leaves that OS-level lock held by the owner's
thread while it is parked. The owner's own code can then re-enter it, because the lock is
re-entrant per thread. That case is in the divergence scope too.

Then the two threads deadlock. Today such a pull runs the body on the requester. These cases are
recorded in `docs/rakudo-divergences.md` when the slice lands, and they need the user's approval
before then. Two threads that read each other's parked gathers while both wait in `wait_until` do
not deadlock: each serves the other's request at its own wait. The slice tests that.

A body resumed for a requester runs on the owner's thread, so `$*THREAD` in the body (and in a
callee it resumes) is the owner's thread. rakudo runs a continuation on the thread that resumes
it, so there it is the requester's. This is recorded as a divergence too, needing the same
approval. A gather in snapshot mode is not affected by any of this: it moves between threads as
before.

### 2.9 Miri

The required `miri` job runs the `gc::` tests with `--no-default-features --features native`.
`corosensei` switches stacks with inline assembly, which Miri cannot execute, so no Miri test runs
the coroutine. Its soundness rests on `corosensei`'s own API and a `security-audit` pass on the
slice that adds it. Because §2.2 shares no `&mut` across a switch, no mutsu code depends on an
aliasing argument that Miri would have to check.

### 2.10 Thread-locals

mutsu has about 250 `thread_local!` statics. A switch moves execution between the body and the
puller on the same thread, so each one has to be classified before the slice lands:

- **Caches and interning tables** (memo maps, symbol and key tables, encode tables). A body and its
  puller may share them, as two calls on one thread do. Nothing is saved.
- **Thread identity** (`MUTSU_THREAD_ID`, the interpreter-thread registration, the lock re-entry
  map). These describe the OS thread, and the body runs on it, so they are not swapped. The lock
  hold count is the exception: it is execution-scoped (below), so that point 3 of §2.8 counts only
  the owner's own frames.
- **Execution-scoped state** (the stack floor and segment count of §2.3, depth counters, the
  current source line, the current unit source, in-progress and re-entry guards, held container
  stripes and read cells). These describe the code that is running now. Each switch saves the
  current values and installs the target's, in LIFO order.

The slice adds one registry of switch-scoped thread-locals, which the switch walks, and a
`make checks` ratchet that fails on a new `thread_local!` that is not classified in a list file, so
that a later thread-local cannot silently leak between a body and its puller.

## 3. Consequences

- `take` at any call depth yields as in rakudo. `sub`-based generators, Coro::Simple and recursive
  tree walkers (`sub walk($n) { take $n; walk($_) for $n.kids }`) are lazy.
- The order of side effects matches rakudo for a take in a callee, and an exception after a take is
  raised by the pull that reaches it. The roast gather tests that pin the order for a take in the
  body keep passing, because snapshot mode does not change.
- The first slice's tests pin the three programs of §1.1 and the dynamic lookup of §1.3, both for a
  take in the body of a stackful gather and for a take in a callee. They also pin the `LEAVE`
  behavior and the `last` of §2.5, a gather started on a worker and read further on the main thread
  (§2.8), two threads reading each other's parked gathers without deadlock, a request deferred
  while the owner holds a `Lock`, and dropping a parked gather from another thread.
- Stack memory: each parked stackful gather holds one pooled stack, reserved with guard pages. Only
  the touched pages are committed.
- **Known limit: a cycle through a parked stack leaks.** The cycle collector does not trace a
  parked coroutine's frames or its fork. A cycle `LazyList → coroutine → parked frame → LazyList`
  (a body that holds its own gather, `my $g; $g = gather { f($g) }`) is never collected while the
  body stays parked. Its refcounts keep it alive, which is safe, but it is not reclaimed until the
  program ends. A gather that runs to completion releases its stack, which breaks the cycle.
- One new dependency (`corosensei`, plus its small dependencies), under `native`. mutsu calls only
  its safe constructors (`Coroutine::new` / `with_stack`, whose `'static` bounds the owned fork
  meets), never `with_stack_unchecked` or `force_reset`. No new `Interpreter` field: the coroutine
  table, the stack pool and the drop queue are per-thread state of `async_state`.
- The current suspend machinery (`gather_suspend_pending`, `for_iteration_take_suspend`,
  `take_defer_to_op_end`) stays for snapshot mode. It does not retire.

## 4. Alternatives considered

### Option A': stackful body on the puller's interpreter, with a context swap

Run the coroutine on the puller's `Interpreter`, and at each switch swap an `ExecContext` (value
stack, locals, frames, env chain, topic and gather fields) between body and puller. This avoids
the fork, but it needs unsafe code of mutsu's own, and that code is not sound. The body's Rust
frames hold `&mut Interpreter` (protected function arguments) while it is parked, and the puller
writes the same object through its own `&mut`. That is a protector violation under both Stacked
Borrows and Tree Borrows: undefined behavior, not just a limit of Miri.

There are mitigations: pass a `*mut Interpreter` in the resume input and back in the yield output,
reborrow from the returned pointer after every switch, and never keep an interpreter field in a
local across a `take`. But every frame between the body and the take holds a protected
`&mut self` by construction, because `take_value(&mut self)` is reached through ordinary method
calls. The mitigation cannot be complete without changing how the whole VM passes the interpreter.
It would also need the user's approval as an exception to the memory-safety rule in AGENTS.md.
ADR-0013 is the precedent for fixing such a shape instead.

Rejected. The fork removes the shared `&mut` altogether. This option comes back only if the fork's
cost cannot be brought under the 1% budget, and then only with that number in hand.

### Option B: every frame resumable (stackless VM)

Save each frame's ip and locals, replace the Rust recursion of `run_compiled` with an explicit
frame stack, and turn every native helper that calls Raku code into a resumable state machine
(`map`, `sort` comparators, dispatch helpers, phaser runners). This is correct and needs no stack
switch. But it rewrites the core of the VM, every callback site and the JIT's call convention, and
that size is out of proportion to one semantic gap. It stays the answer if mutsu ever wants
first-class continuations for other features.

### Option C: run the body on an OS thread

Run the body on its own thread, on a fork, with a rendezvous channel for each take. This is fully
safe code too, and the fork shares lexicals correctly (ADR-16595: `start` blocks write outer
lexicals through the same fork). The obstacles are cost and semantics:

- A parked OS thread per live gather costs a kernel thread and its stack.
- Each pull is two cross-thread handoffs.
- Code that relies on running on the puller's thread behaves differently (a thread-local,
  `$*THREAD`, a lock the puller holds).

The coroutine on a fork keeps the fork's sharing model, runs on the puller's thread and switches
in user space. Rejected. It is the fallback if `corosensei` turns out to be unusable on a required
release target.

### Option D: take-aware callee analysis

Compile a routine that may reach `take` as resumable, and leave the rest as they are. Calls are
dynamically dispatched (methods, closures passed in, `&$f`), so "may reach take" is unknowable at
compile time without treating nearly everything as resumable, which is Option B again. Rejected.

### Option E: keep the divergence

Document "a take in a callee buffers until the callee returns" in `docs/rakudo-divergences.md`. That
leaves Coro::Simple red and keeps the infinite-generator case an out-of-memory crash. Rejected: the
ecosystem target is 100% green.

## 5. Open questions

1. **The exact marking (§2.6).** Start with the op classes listed there, and narrow only on a
   measured cost.
2. **What the fork costs for a gather.** `spawn_clone` copies the env entries a thread needs. A
   gather body may need less, because it shares the thread, so a lighter fork for this use is
   possible. The first slice measures it before deciding.
3. **Moving a parked coroutine between threads (§2.8).** That would replace the resume request
   with an `unsafe impl Send` for the parked coroutine, which AGENTS.md bans without the user's
   approval. Not planned. The resume request keeps every cross-thread read working without it.
