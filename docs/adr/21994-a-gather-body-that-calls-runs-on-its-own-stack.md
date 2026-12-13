# ADR-21994: A gather body that makes calls runs on a stack of its own

- **Status**: Proposed
- **Date**: 2026-12-13
- **Deciders**: tokuhirom, Claude
- **Issue**: [#21994](https://github.com/tokuhirom/mutsu/issues/21994) (REA dist Coro::Simple
  `t/fibonacci.t`, part of #21827)
- **Related**: [ADR-10779](10779-interpreter-subsystems-and-upward-call-traits.md) (the
  execution context becomes one subsystem, not new `Interpreter` fields), [ADR-11678](11678-gather-is-a-deferred-seq-source.md) (a gather is a deferred
  `SeqSource` over the `LazyList` coroutine; this ADR changes how that coroutine suspends, not
  where it lives), [ADR-0001](0001-gc-strategy-and-phasing.md) (refcount plus cycle collector:
  why values on a parked stack stay alive), [ADR-0100](0100-deep-recursion-raises-on-native-stack-headroom.md)
  and [ADR-17392](17392-user-thread-stacks-grow-in-segments.md) (the per-thread native stack
  floor and its segments, which a stack switch has to carry), #20844 / #20854 (the furthest the
  current model goes: a take in a callee of a loop that the gather body owns)

## 1. Context

### 1.1 The divergence

A `take` suspends a rakudo gather wherever it runs, because rakudo resumes the body through a
continuation (`nqp::continuationcontrol`). In mutsu, a `take` that runs in a routine called by
the body does not suspend the gather. The callee runs to completion and its takes are buffered.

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

rakudo prints `1` only. mutsu prints `after1` and `after2`, then `1` (measured 2026-12-13, rakudo
2026.11 and mutsu main `aa513c95`).

Coro::Simple hits this. Its `coro` wraps the user's sub as `gather { block |@params }`, and the
test's sub loops over `(1, 1, *+* ... *)`. Any library that builds generators out of subs
(`sub producer { ... take ... }`, called from a `gather`) has the same problem. The REA sweep finds
only this one file today, but it is the general form of "take is a coroutine yield".

### 1.2 Why the current model cannot do it

A bounded pull (`fill_lazy_list_vm_n` in `src/vm/vm_helpers_lazy_pull.rs`) runs the gather body's
compiled code inline. It saves the puller's env, locals frame, value stack, upvalues and state
scope, then restores them afterwards. When the take limit is reached, the body unwinds with
`LAZY_GATHER_TAKE_LIMIT_SIGNAL` and `GatherCoroutineState` (`src/value/mod.rs`) records what is
needed to re-enter **the body's own frame**: `ip`, `locals`, `stack`, `env`, given scopes and a
`for` loop's resume position.

Nothing records how to re-enter a frame below the body. The callee's `run_compiled` lives on the
Rust stack, and unwinding to the body's frame pops it, along with its locals, its
`routine_stack` entry and its env overlay. So a take in a callee can only set
`gather_suspend_pending`. The body's frame acts on that flag at its next instruction or loop
boundary, which is after the callee returns. #20854 made a loop **in the body** stop at its
iteration boundary when the take is in a callee. That is as far as a snapshot of one frame goes.

Making every frame resumable (Option B below) would fix this inside the current model, but it
means replacing the Rust recursion of the VM and of every native helper that calls back into Raku
code.

## 2. Decision

### 2.1 A gather body that makes calls runs as a stackful coroutine

When the first pull of a gather starts its body, and the body's compiled code contains a call (see
§2.6), the body runs on a coroutine stack of its own. A `take` at any depth, when it reaches the
pull's limit, **yields** from that stack to the puller instead of unwinding. The next pull resumes
the coroutine where it stopped, with every Rust and Raku frame between the body and the take
intact. When the body returns, the coroutine finishes and the gather is exhausted, as today.

The primitive is the `corosensei` crate (0.3; a safe API over an mmap'd stack with a guard page;
x86_64, aarch64, arm, riscv64 and loongarch64, on Linux, macOS and Windows). It is a platform
layer, which the dependency policy in `Cargo.toml` allows under (b). It goes under the `native`
feature, like `stacker`, which mutsu already uses. `stacker` can grow a stack, but it cannot
switch away from one and back, so it cannot do this.

### 2.2 The execution context is swapped at each switch

The interpreter keeps the state of the running code in fields of `Interpreter`. A parked body and
its puller must never interleave pushes on those fields. They move into one `ExecContext` struct,
and each switch exchanges the body's and the puller's contexts with `std::mem::swap` (O(1): the
fields are vectors and handles).

The context is the state that describes "where execution is", which is what the inline pull saves
and restores today, plus the frames below it:

- the value stack (`stack`), `locals`, `upvalues`, `trir` stacks, `outer_scope_locals`,
  `enter_result_stack`;
- `call_frames`, `routine_stack`, `callframe_stack`, `block_stack`, `block_scope_depth`,
  `nested_run_depth`, `current_code`, `resume_ip`;
- the env chain (`env`), `topic_state` (including the inline given scopes), the state scope id in
  `lexicals`, `mark_ctx`, and the pending per-call fields (`pending_*`, `static_call_args`,
  `literal_native_args`, `rw_param_rebinds`, `local_bind_pairs`);
- the gather fields of `async_state` (`gather_items`, `gather_take_limits`, the suspend flags and
  resume state), so a gather pulled from inside another gather's body keeps its own collector;
- the dynamic-variable stack and the control state (`control`) of the running code.

Everything else stays shared: the registries, caches, module and type state, the GC heap, and the
I/O handles. A gather already shares them today. The first slice writes the exact field list
into the code, with one line per field saying why it moves or stays. A missed field shows up as
state that leaks between the body and the puller, so the slice adds a debug assertion that each
context returns to its own shape across a switch.

### 2.3 The native stack floor moves with the stack

`native_stack` keeps a thread-local `STACK_FLOOR` and `SEGMENTS_LEFT` (ADR-0100, ADR-17392). Each
switch saves the current thread's values and installs the target stack's, so the deep-recursion
guard on a coroutine stack measures that stack. A coroutine stack is sized like a segment
(`SEGMENT_BYTES`) and reserved through `stack_budget`, so a body that recurses deeply gets the
usual "Too deep recursion" error. It may also grow onto segments from there, as a thread does.

### 2.4 The unsafe contract

The body runs with `&mut Interpreter` live in its frames while it is parked, and the puller uses
the same interpreter in the meantime. The coroutine is entered with a raw `*mut Interpreter`, and
these rules make the interleaving safe:

1. A coroutine is resumed only from `fill_lazy_list_vm_n`, synchronously, on the thread that
   started it, and only with its owning `Interpreter`. Body and puller never run at the same
   time.
2. A yield is reached only through a call that receives the body's `&mut Interpreter`
   (`take_value`). From the body's side, everything the puller does while it is parked happens
   inside that call, so the compiler already has to assume that the interpreter changed.
3. A switch swaps the context (§2.2) and the stack floor (§2.3) before control moves, and swaps
   them back right after it returns.

The resume/yield pair is the only unsafe code. It carries a SAFETY comment that cites these
rules, and the PR that adds it gets a `security-audit` pass. Miri's Stacked Borrows model would
reject rule 2's pattern, a `&mut` that is used again after another path wrote through the same
pointer. That is a known limit of the model for stackful coroutines in Rust, and it is listed as
an open question (§5).

### 2.5 Errors, `last` and drop

- An exception or a control signal (`last`, `return` out of the gather) that leaves the body is
  the coroutine's return value (`Result<_, RuntimeError>`). It crosses the switch as a value. A
  Rust panic in the body is caught by `corosensei` and re-raised in the puller.
- An abandoned gather does **not** run the body's `LEAVE` phasers. rakudo drops the continuation
  without resuming it. With `gather { LEAVE say "body left"; f(); take 3 }`, where `f` has its own
  `LEAVE`, and only `[0]` pulled, rakudo prints neither message (measured). mutsu prints `f left`
  today, because `f` runs to completion.
- The body's Rust frames still have to be released, or the values they hold leak. A parked
  coroutine is owned by its `Interpreter`, in a table in `async_state` keyed by the gather's id. The `LazyList` holds
  only that id and the owner. When the `LazyList` is dropped, possibly by a GC sweep or on another
  thread, the id goes on the owner's graveyard queue. The owner drains the queue at a safe point
  (the next pull, or a statement boundary). It swaps the body's context in and lets `corosensei`
  force-unwind the stack. That unwind is a Rust unwind, not a Raku exception, so no Raku phaser
  runs, but the Rust guards on that stack restore what they guard. Dropping the `Interpreter`
  drains its table first, while every field is still alive.

### 2.6 Which gathers use it

Snapshot mode stays the path for a body whose takes are all in its own frame. That is the common
case, and it is benchmarked (#19680). The compiler marks a gather body as **stackful** when its
compiled code contains a call op: a sub or method call, a closure invocation, or a native helper
that runs a callback. A body without one cannot reach a take in a callee. It keeps the inline
pull, which costs the same as today.

Bodies that make calls but never take in a callee also go stackful, which costs a coroutine stack
and a context swap per pull. Two measures keep that cheap:

- Stacks come from a per-interpreter pool. A finished or drained coroutine returns its stack, so a
  `gather` in a loop does not mmap a stack each time.
- A pull that the puller's context already satisfies (the cache has the elements) does not
  switch.

The first slice measures `scripts/bench-det.sh` on the gather benchmarks and on the whole suite,
and lands only if no benchmark is more than 1% worse. If the cost shows up, the marking narrows,
for example to bodies whose calls are not to routines known not to take. The ADR does not fix
that narrowing up front.

### 2.7 Builds without the stack switch

The wasm32 build (playground, npm package) and a build without `native` have no `corosensei`. They
keep snapshot mode for every gather, which is today's behavior there. The divergence in §1.1 then
remains in those builds only. It goes into `docs/rakudo-divergences.md` as a build-specific row.

### 2.8 Threads

A gather started on one thread and pulled from another while its body is parked is rare. A
`start` block that pulls a gather that nobody has pulled yet starts the coroutine on its own
thread. That case works. A parked coroutine cannot move between threads, because its stack holds
`!Send` state. A pull from another thread then fails with an error that says the gather is
suspended on another thread. A gather in snapshot mode moves as before, so only a body that makes
calls can hit this.

## 3. Consequences

- `take` at any call depth yields as in rakudo. `sub`-based generators, Coro::Simple and
  recursive tree walkers (`sub walk($n) { take $n; walk($_) for $n.kids }`) are lazy.
- The order of side effects matches rakudo for a take in a callee. The roast gather tests that
  pin this order for a take in the body keep passing, because snapshot mode does not change.
- Stack memory: each parked stackful gather holds one pooled stack, reserved with guard pages. Only
  the touched pages are committed. A program that holds many parked gathers at once (10,000 live
  generators) commits about 8 KiB for each one it has run, plus each body's real depth.
- The moved fields become one subsystem, `ExecContext`, in the sense of ADR-10779: they leave
  `Interpreter`, and its holder field is allowed in `scripts/interp-fields.d/`. No other field is
  added to `Interpreter`. The table of parked coroutines and the graveyard queue (§2.5) live in
  `async_state`. Code that reads a moved field reads it through the context. That is a mechanical
  change, and it touches many files.
- One new dependency (`corosensei`, plus its small build-time dependencies), under `native`.
- The current suspend machinery (`gather_suspend_pending`, `for_iteration_take_suspend`,
  `take_defer_to_op_end`) stays for snapshot mode. It does not retire.

## 4. Alternatives considered

### Option B: every frame resumable (stackless VM)

Save each frame's ip and locals, replace the Rust recursion of `run_compiled` with an explicit
frame stack, and turn every native helper that calls Raku code (`map`, `sort` comparators,
dispatch helpers, phaser runners) into a resumable state machine. This is correct and needs no
unsafe code, but it rewrites the core of the VM and every callback site. It also makes the JIT's
call convention resumable. Its size is out of proportion to one semantic gap, so it is rejected
for now. It stays the answer if mutsu ever wants first-class continuations for other features.

### Option C: run the body on an OS thread

The body would run on its own thread, with a rendezvous channel for each take. `Interpreter` is
not `Sync`, and a clone of it breaks writes to the lexicals that the body shares with its outer
scope. A thread per live gather also costs far more than a coroutine stack. Rejected.

### Option D: take-aware callee analysis

Compile a routine that may reach `take` as resumable, and leave the rest as they are. Calls are
dynamically dispatched (methods, closures passed in, `&$f`), so "may reach take" is unknowable at
compile time without treating nearly everything as resumable. That is Option B again. Rejected.

### Option E: keep the divergence

Document "a take in a callee buffers until the callee returns" in `docs/rakudo-divergences.md`. That
leaves Coro::Simple red and keeps the infinite-generator case an out-of-memory crash, not an error.
Rejected: the ecosystem target is 100% green.

## 5. Open questions

1. **Miri.** Stacked Borrows rejects the aliasing in §2.4 rule 2. The CI Miri job (if one runs this
   code) either excludes the coroutine tests or runs under Tree Borrows, if that accepts it. The
   first slice measures which.
2. **The exact marking (§2.6).** Start with "any call op" and narrow only on a measured cost.
3. **Cross-thread resume (§2.8).** If a real program needs it, the alternative is an
   `unsafe impl Send` for the parked coroutine, after an audit of the thread-locals that body frames
   can hold across a yield. Not planned.
