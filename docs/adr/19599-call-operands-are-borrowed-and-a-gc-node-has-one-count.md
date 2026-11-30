# ADR-19599: A method call borrows its local operands, and a GC node keeps one reference count

- **Status**: Accepted (maintainer approval on PR #19620, 2026-11-29; proposed 2026-11-29).
  §7 (D3 as implemented: std's `Arc` kept) is Accepted (maintainer decision 2026-11-29, on #19679).
- **Deciders**: tokuhirom, Claude
- **Issue**: [#19599](https://github.com/tokuhirom/mutsu/issues/19599) (carrier and
  measurements). Bench rows: `bench-class@section+jit` (1.89x rakudo, the last OO row behind)
  and `method-call@section+jit`.
- **Related**: [ADR-0001](0001-gc-strategy-and-phasing.md) §3-8 and §7 (the cycle collector
  is shipped and default on; layer 3c, biased refcounting, is frozen),
  [ADR-12814](12814-concurrency-memory-safety-follows-rakudo.md) (memory safety under
  concurrency), [ADR-18393](18393-slot-frame-without-env-overlay.md) (the slot frame),
  [ADR-19510](19510-an-instance-is-one-allocation.md) (an instance is one allocation),
  [ADR-19540](19540-deoptimization-is-not-ruled-out.md) (deopt is allowed), and the method
  kernels (ADR-19315 §2 item 2, ADR-19537 D3; `src/vm/vm_method_kernel.rs`).

## 1. Context

### 1.1 Where a handle's refcount traffic comes from

A method call reads its receiver and its arguments from the operand stack. For
`$p1.distance-to($p2)` the compiler emits

```
GetLocal(0)          ; push a clone of $p1
GetLocal(3)          ; push a clone of $p2
ContainerizePair     ; identity on a non-Pair
CallMethodMut{distance-to, arity 1, target_slot 0}
```

and the call, once it has its answer, truncates the stack back over the two clones
(`try_method_site_ic_kernel`, `src/vm/vm_method_site_ic_kernel.rs`). For a GC-managed value
(`Instance`, `Array`, `Hash`, a cell) each of those clone/drop pairs is:

| step | work |
|---|---|
| clone | `payload_op(CloneBump)` → `Gc::clone`: `header.strong.fetch_add`, a `color` store, the backing `Arc`'s strong increment |
| drop | `NanBox::drop` → `release_nested` → `Gc::drop`: `collecting()` load, `header.strong.fetch_sub`, `gc_enabled()`, a `buffered` load, then the `Arc`'s strong decrement |

That is ~150 Ir and four atomic read-modify-writes per handle. R's callgrind run (#19599, main
2026-11-29) put the post-call truncate of `method-call` at ~400 Ir per call; on `bench-class`,
139k `Gc<InstanceAttrs>` drops for 14k objects created.

The work is pure overhead for the calls whose callee never keeps the operand. A method kernel
(a leaf method run as a straight-line evaluation) reads its receiver's attributes and its
arguments' accessors through `&Value`; a generated-accessor read takes `&Value` and returns a
clone of one attribute. Neither stores, captures or returns the operand, so the clone exists
only because the operand stack owns its values.

MoarVM passes an object reference in a register and keeps no reference count at all; the
reference is a pointer and the GC traces the frame.

### 1.2 Two independent costs

1. **The clone itself.** A call whose callee does not keep an operand need not clone it. This
   is local to the VM's call path.
2. **Two counts per handle.** `Gc<T>` (`src/gc/gc_ptr.rs`) keeps `header.strong`, the
   GC-visible count, in lockstep with the backing `Arc`'s strong count, so every clone and
   every drop of *any* handle — call operand or not, interpreter or JIT shim — pays two atomic
   RMWs. The second count exists because trial deletion decrements and restores the GC-visible
   count without touching the `Arc`, and because the collector holds strong `Arc`s (drained
   candidates, traced children) that must not read as program references.

### 1.3 What was tried

- Skipping `release_nested`'s depth bookkeeping for a survivor drop (branch
  `perf/survivor-drop-skips-depth-guard`, R session): the survivor path measured ~90 Ir, and
  the A/B was within ±0.2% on `bench-class`, `bench-ctor` and `method-call`. The thread-local
  bookkeeping is not the cost; the refcount traffic is.
- Inlining that attempt into `NanBox::drop` grew every inlined drop and lost the gain.

## 2. Decision

### D1. A call borrows the operands it reads from local slots (stage 1)

The bytecode does not change. A per-chunk memo (`CompiledCode::borrow_call_site`, computed
once from the ops like `local_read_plain`) marks every `GetLocal` that starts a *borrowable call
shape*:

```
GetLocal(r)                 ; the receiver; CallMethodMut's target_slot is r
GetLocal(a1) [ContainerizePair]
...
GetLocal(an) [ContainerizePair]
CallMethodMut{arity n, no modifier, not quoted, no out-of-band named arguments}
```

When the interpreter reaches a marked `GetLocal` and its slot holds an instance (a tag test on
the word the `GetLocal` loads anyway, so an unmarked read or a non-instance receiver pays only
that test), it tries the *borrowed call*: every operand slot must pass the `GetLocal` fast
path's own plain-read test, no slot may repeat, and the call site's inline cache must hold an
answer of a *borrowing lane* for the receiver's class. Then the lane runs on the operands in
place, its value is pushed, and execution continues after the `CallMethodMut`. Otherwise the
`GetLocal` runs as itself and the unchanged sequence follows.

"In place" is a move, not a reference: each operand is moved out of its slot with
`mem::replace(slot, Value::NIL)` (a bit copy of the NaN-box word; `NIL` is a tag constant), the
lane reads the moved values as `&[Value]`, and they are moved back. No count is touched, no
`unsafe` is written, and no reference into `Locals` is held while the lane has `&mut
Interpreter`.

**The borrowing lanes are a closed list**, each one a lane whose contract already is "reads the
operands through `&Value`, returns a fresh value":

1. the method kernel (`try_method_kernel`), reached exactly as `try_method_site_ic_kernel`
   reaches it today, with the same gates;
2. the generated-accessor read (`accessor_lane_read`), reached as the site cache's `Accessor`
   action reaches it today.

The stack-based site-cache paths and the borrowed call share the same functions; only where
the operands live differs. A lane is added to the list only by a decision that its callee
cannot keep an operand.

#### Soundness

- **No use-after-free, whatever the lane does.** Nothing is borrowed in the Rust sense across
  an interpreter call: the operands are owned by the borrowed call's Rust frame for the length of the
  lane, exactly as the clones were owned by the operand stack, and the lane gets `&Value`. A
  lane that wanted to keep an operand would have to `clone()` it, which counts the new handle;
  a value that died while moved out would have to lose its last handle, and the moved word *is*
  a handle. Memory safety therefore follows from safe Rust and does not depend on the lane list.
- **The escape analysis is of the lane, not of the program.** It is not "this operand does not
  escape in this program" (which mutsu's analyses get wrong — the roles-6e regression AGENTS.md
  cites), but "this lane never keeps an operand", a property of a few hundred lines of VM code
  that is true for every program. A lane outside the list leaves the `GetLocal` to run as itself. So the
  analysis is conservative by construction: a new lane, a new op or a new value kind can only
  make the borrowed call decline more often. (A lane that kept an operand would still be sound, by the
  point above; it would only stop saving anything.)
- **What the slot holds during the lane.** The slot reads `Nil` while its value is out. The
  lanes do not read caller slots: a kernel reads its own parameters (the moved operands), its
  receiver's attribute cells and accessor lanes; an accessor read reads one attribute cell.
  Neither runs user code, resolves a name or raises (a kernel bails instead), so no `CALLER::`,
  `callframe`, backtrace, `DESTROY` or env-mirror read can observe the slot. A debug assertion
  checks that each slot still holds `NIL` before its value is put back.
- **Evaluation order is unchanged.** The borrowed call runs at the receiver's `GetLocal`,
  and the shape test requires nothing between the reads and the call, so every read happens at
  the same point of the program as before.
- **Equivalence with the unborrowed call.** The plain-read test is the `GetLocal` fast path's
  (#8332): a slot that passes it is read by `GetLocal` as `locals[slot].clone()`, so the lane
  sees the same values. `ContainerizePair` is the identity on a non-`Pair`, and both lanes
  require instance operands (a kernel requires every argument to be a plain instance of its
  key's class; the accessor lane has no arguments). `CallMethodMut`'s layers in front of its
  site cache (the scalar row front, named-argument materialisation, lazy named arguments)
  decline an instance receiver with no named arguments, which is the only shape the borrowed call
  takes. The site's entry and exit effects (`ctor_lane_candidate`, the pending argument
  sources, the rw writeback, `hllize_method_return`) are applied exactly as the stack lanes
  apply them.
- **The cycle collector.** A moved value keeps its count, so the collector sees one handle
  fewer than with the clone, never one more than exist. Trial deletion explains internal edges
  only; the moved handle is an external count, so the node is rooted exactly as when its clone
  sat on the operand stack.
- **Threads (ADR-12814).** `Locals` belongs to one interpreter thread. A slot another thread can
  reach holds a `ContainerRef` cell (a captured or shared variable), which the plain-read test
  excludes, so the borrowed call only ever moves thread-private words. Guarantee 2.1-2 (mutsu's own
  sharing is sound unconditionally) is untouched: no count, registry or cell is touched
  differently.
- **The JIT.** The range compiler lowers a marked `GetLocal` as a shim call in front of its
  ordinary lowering. The shim answers `SKIP` when it ran the call, and the generated code then
  branches to the op after the `CallMethodMut` (registered as a block target, the same pattern
  as `LexImportCall`); otherwise the native code continues with the ordinary `GetLocal` it
  would have run. The JIT never inlined an instance read (Tier B inlines only refcount-free
  scalars), so the marked read already went through a shim. The method kernels themselves
  (J2's area) are called unchanged.
- **The slot frame (ADR-18393).** The borrowed call runs in the caller's frame. A kernel or accessor
  read builds no callee frame, so there is no callee slot that could hold a borrowed value. A
  call that does build a frame (the plan replay) is outside stage 1 and still clones.

#### Why no new op

- **A borrowing `GetLocal` variant**: 66 match arms in 35 files read `OpCode::GetLocal(slot)` to
  learn which slots a chunk reads (liveness, capture, mutation and JIT-eligibility analyses). A
  missed arm there is a silent wrong answer.
- **A no-op prefix op in front of the call** (this ADR's first draft): correct by construction,
  but every *admission list* that compiles a body natively — the method kernels, the loop
  kernels, the JIT range compiler, slot-frame admission — declines an op it does not know. A
  method body containing `$other.x` would have lost its kernel, and a loop calling `$i.Num`
  its loop kernel: a regression wherever one list was missed.
- **A memo keyed by op index** changes no op. Every analysis and every native compiler sees the
  bytecode it saw before; only the interpreter's `GetLocal` arm and the JIT's lowering of
  `GetLocal` consult it, and a chunk the memo was never computed for simply never borrows.

### D2. An operand that escapes is moved on its last use (stage 2, not decided here)

The plan replay binds the receiver and arguments into the callee's slot frame, so it needs an
owned handle and cannot borrow. Where the operand's slot is dead after the call (no later read,
no closure capture, no env mirror, not a loop-carried variable), the read can *move* the value
instead of cloning it. That needs a liveness analysis that is sound for every read path,
including name-keyed ones, and is the riskier half; it is recorded here as the next stage and
needs its own measurement before it is decided.

### D3. A GC node keeps one reference count (stage 3)

`Gc<T>` stops keeping `header.strong` beside the `Arc`'s count:

- **clone** is one strong increment. The `Black` store is dropped: in a synchronous collector a
  stale `Purple` on a live node costs one wasted trial deletion (the scan finds the external
  count and restores it), never a wrong reclaim.
- **drop** is one strong decrement, whose result decides survivor buffering as `prev` does
  today.
- **trial deletion** works on a *scratch* count, written for each suspect at the start of a
  collect, under stop-the-world, as the strong count minus the handles the collector itself
  holds, and discarded at the end. Live counts are never decremented by the collector.

std's `Arc` does not return the previous count from a drop or let the collector read a count
net of its own handles, so this replaces the `Arc` with a node of mutsu's own (one strong and
one weak count, the payload `UnsafeCell` as today). Its prerequisites are what make it a
separate stage:

1. **The collector must hold no strong handle while a mutator runs.** Today
   `drain_candidates` upgrades the weak candidate entries to strong `Arc`s *before* the
   stop-the-world, and `Gc::make_mut` judges uniqueness by `header.strong == 1` precisely so
   that those `Arc`s do not count. With one count, a collector-held handle would make a unique
   container look shared, and `make_mut` would copy it: container identity silently severed.
   The drain therefore moves under the stop-the-world (or keeps weak entries until then), and
   tracing visits children by reference instead of through `Gc::erased` clones.
2. **Dead-node detection** (`gc_strong() == 0` on a drained handle today) becomes "the strong
   count equals the collector's own handles".
3. **`MUTSU_GC_VERIFY` and the Miri-pinned borrow shapes** (`src/gc/borrow_shapes.rs`) are
   re-proved against the new node, and every `unsafe` in it carries its `// SAFETY:`.

ADR-0001 §3-8's rationale ("all the JIT does is emit Arc inc/dec") is kept: the JIT still
emits no barrier and no stack map, it only calls a cheaper inc/dec.

## 3. Staging and expected gain

| stage | what | touches | expected |
|---|---|---|---|
| 1 | D1: borrowed operands for kernel and accessor lanes | the per-chunk site memo, `GetLocal`'s interpreter arm and JIT lowering, the site cache's lane entry points | measured below: −4.0% Ir on `method-call`, −2.8% on `bench-class` (JIT on) |
| 2 | D2: last-use move into a callee frame | a liveness analysis, `GetLocal`'s move form | estimate: the plan-replay calls stage 1 leaves (frames), one receiver clone/drop each, ~1-2% on `bench-class`; to be measured before it is decided |
| 3 | D3: one count per node | `src/gc/gc_ptr.rs`, `src/gc/collect.rs`, the drain under STW | estimate: two of the four RMWs and the color store per handle, on every container handle; mostly cycles, few Ir (an RMW is one instruction but ~20 cycles uncontended) |

Stage 1, measured with callgrind on a profiling build, `BENCH_DET=1`, second run after the build
(the module cache warm), both sides built from `main` @ `17f94758a` (which already has the JIT's
native kernel-site arms, ADR-19537 S2/S3):

| benchmark | JIT | base Ir | stage 1 Ir | change |
|---|---|---:|---:|---:|
| `method-call` | on | 123,548,653 | 118,637,003 | −4.0% |
| `bench-class` | on | 176,394,244 | 171,468,201 | −2.8% |
| `bench-ctor` | on | 218,409,460 | 215,435,881 | −1.4% |
| `method-call` | off | 240,259,890 | 244,317,029 | +1.7% |
| `bench-class` | off | 301,590,669 | 306,266,479 | +1.6% |
| `bench-ctor` | off | 214,810,190 | 213,013,027 | −0.8% |

With the JIT off the method kernels do not run, so a call with arguments never borrows (it is
refused before any probe), but an arity-0 call still probes the site entry before finding a plan
it cannot borrow from, and every `GetLocal` pays the instance tag test. JIT-off rows are not a
perf target (perf-tuning skill §6); a per-site memo of "this site's answer does not borrow" would
remove the probe and is a follow-up.

On the rakudo ratio (perf-tuning §5a): `bench-class@section+jit` is 1.89x rakudo, so reaching
parity needs a 1.89x cut. Stage 1 is worth ~1.03x. The stages are about the refcount layer's
share, which `payload_op` + `release_nested` put at ~11% of `bench-class` inclusive: even all of
it is ~1.12x. The rest of the ratio is in the call and construction paths (ADR-18393,
ADR-19510 and their successors), not in this ADR.

## 4. Risks

- **A reader of the slot during the lane** would see `Nil`: a wrong answer, not a memory error.
  The listed lanes run no user code and resolve no names; a future kernel op that resolves
  names, or a lane that can run user code, has to stay off the list. This is what the closed
  list guards, and why it is closed.
- **A lane that writes the slot** would have its write overwritten when the value is moved
  back. The listed lanes cannot write a caller slot; the debug assertion that each slot still
  holds `NIL` before the move back catches a future one.
- **Stage 3 is a rewrite of the GC's core primitive.** It is staged after 1 and 2 and is
  gated on its own measurement and on `MUTSU_GC_VERIFY`/Miri passing.

## 5. Alternatives rejected

- **A borrowed `Value` kind** (a word that points at a slot without owning it): its lifetime is
  not expressible to the borrow checker, and every value consumer would have to learn not to
  keep it. Unsound by default.
- **A borrowing `GetLocal` variant**: see D1, "Why no new op".
- **Biased reference counting (ADR-0001 layer 3c)**: makes each RMW non-atomic on the owner
  thread but keeps both counts and every clone/drop call; D3 removes half the work and D1 the
  whole of it on the hot call shapes, without a per-thread owner field.
- **Deferred reference counting of stack roots**: needs the collector to scan the operand stack
  and slots, i.e. root knowledge ADR-0001 §3-3 rules out.

## 6. Open questions

- Whether the plain `CallMethod` (a non-variable receiver) and `CallFunc` sites get a borrowed form
  too: they read operands built by expressions, not slots, so D1 does not apply; D2/D3 do.
- Whether the plan replay can bind a borrowed receiver as `self` when the callee's slot frame
  provably never stores `self` (a stage-2 refinement of D2).

## 7. Amendment (2026-11-30, Accepted): D3 keeps std's `Arc`

Stage 3 was measured before it was built, and it is built differently from §D3's sketch.

### 7.1 Measurement

R3's estimate (#19599) put D3 at 0.2-0.6% by Ir, but at ~2-6% by cycles, because an atomic
RMW is one instruction but ~20 cycles. A wall-clock A/B settled which. The branch
`perf/19599-d3-ab` built a probe and its base (`main` @ `dd784256`) on one runner and ran them
interleaved (JIT on, each binary with its own module cache). The probe was D3's mutator side
with the collector seeding the scratch count, i.e. this design minus the stop-the-world move.
Medians of `bench-section-seconds` (the `@section+jit` metric):

| CPU | runs per side | `bench-class` | `bench-json-fast-encode` | `bench-json-fast` |
|---|---:|---:|---:|---:|
| Intel Xeon 6975P-C | 31 | −1.79% | −2.80% | −2.88% |
| AMD EPYC 9V45 | 61 | −1.55% | −3.87% | −3.66% |
| AMD EPYC 9V74 | 61 | −0.30% | −1.23% | −1.17% |

So the gain is real but CPU-dependent: about half the cycle estimate, and far more than the Ir
estimate. It clears the 2% bar on the two JSON rows on two of the three CPUs. Run links are on
#19599.

### 7.2 Decision: no node of mutsu's own

§D3 assumed the `Arc` has to go, because std's `Arc` neither returns the previous count from a
drop nor lets the collector read a count net of its own handles. Neither assumption holds:

- **The drop's verdict.** `Gc::drop` needs two answers.
  - *Is this the last handle?* It decides whether the finalizer runs. `Arc::into_inner`
    gives exactly this from the decrement itself (`Some` iff this was the last strong
    handle).
  - *Did handles survive?* It decides whether the node is buffered as a candidate root.
    This answer is a heuristic: buffering a node that then dies costs a dead `Weak` entry,
    which fails to upgrade at the next drain.

  So a drop first loads the count:
  - **1**: exact, because this thread holds the only handle and no other can appear
    (cloning needs a handle; the collector takes handles only under a stop-the-world, which
    waits for this thread). The drop finalizes and releases the `Arc`.
  - **more than 1**: the drop buffers (if not already buffered), then releases through
    `Arc::into_inner`, and finalizes on `Some` (a concurrent drop made this the last
    handle).

  That is one RMW per drop and one per clone, as §D3 wanted, plus a relaxed load.
- **The collector's own handles.** The scratch count is seeded per collect by
  `seed_scratch_counts`. With the world stopped, it walks the subgraph reachable from the
  roots, holding exactly one handle per node in a list (marking a node `White` when first
  seen, so no hash set is needed). It drops the walk's transient handles, then writes each
  node's scratch count as its `Arc` count minus one, or minus two for a root, which `roots`
  also holds. Reading a count net of known holdings needs no extra field.

Keeping the `Arc` keeps `GcBox`'s layout. `header.strong` stays, as the scratch count, so the
allocator work on `GcBox` (#19198) is unaffected. And no new `unsafe` allocation code needs a
Miri re-proof. The one new `unsafe` is `ManuallyDrop::take` in `Gc::drop` (the field is
`ManuallyDrop` so `drop` can hand the `Arc` to `Arc::into_inner`).

### 7.3 Prerequisite 1, as implemented

`collect_cycles_at` now:

1. takes the candidate entries as `Weak`s (`take_candidate_entries`). Their `buffered` flags
   stay set, so no mutator buffers them again.
2. stops the world when other mutators are active. If it cannot, it puts the entries back
   (`requeue_candidate_entries`) and defers.
3. only then upgrades them (`upgrade_candidates`).

So the collector never holds a strong handle while another mutator runs. Consequences:

- `Gc::make_mut` and `get_mut` judge uniqueness by the `Arc` count.
- The pre-STW "dead" partition is gone. An entry that upgrades with the world stopped has a
  live program handle, and a node whose last handle dropped fails to upgrade.
- `Gc::verify_unique_for_aliased_mut` is gone: there is no second count to desync.

Tracing still clones `ErasedGc` handles. That is harmless now, because every trace runs under
the stop-the-world and the seed accounts for the handles it holds. Tracing by reference is no
longer a prerequisite.

### 7.4 What does not change

- The clone no longer stores `Black`, as §D3 said. A stale `Purple` costs one wasted trial
  deletion.
- The candidate buffer holds `Weak`s.
- The JIT emits no inline refcount operations.
- ADR-12814's guarantees are unchanged: a count is still one atomic per handle operation, and
  the collector still runs under the cooperative stop-the-world.
