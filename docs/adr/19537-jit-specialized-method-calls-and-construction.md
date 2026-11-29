# ADR-19537: JIT code specializes method calls, accessors and `new` behind call-boundary guards; deoptimization is weighed per stage

- **Status**: Accepted (maintainer decision 2026-11-29). Amendment §D2a (the spec gate epoch):
  Accepted (maintainer decision 2026-11-29, on #19629). Amendment §D2b (no loop-level guard
  hoisting yet): Accepted (maintainer decision 2026-11-29, on #19651).
- **Deciders**: tokuhirom, Claude
- **Issue**: [#19537](https://github.com/tokuhirom/mutsu/issues/19537) (sub-issue of
  [#19293](https://github.com/tokuhirom/mutsu/issues/19293), the OO bench rows)
- **Related**:
  - [ADR-0004](0004-jit-strategy.md) §2.3: the JIT was built with no guards, no deopt and no OSR
    exit. This ADR adds guards.
  - [ADR-19540](19540-deoptimization-is-not-ruled-out.md): deopt is a permitted option, justified
    per use. It partially supersedes ADR-19315's no-deopt clause.
  - [ADR-19315](19315-speculative-optimization-with-deopt.md): its §3 lists what a deopt costs and
    how it can go wrong. This ADR uses that list to weigh deopt per stage (§3).
  - [ADR-19288](19288-native-int-num-kernels.md): native kernels and their D4 rule, bail and
    rerun from the start.
  - [ADR-19399](19399-construction-kernel.md): the construction kernel.
  - [ADR-18393](18393-slot-frame-without-env-overlay.md): the slot frame.
  - [ADR-0066](0066-call-dispatch-inline-cache.md) and the polymorphic method-site IC
    (`vm_method_site_ic.rs`, #19514).
  - [ADR-0121](0121-instance-attributes-live-in-per-class-slots.md): per-class slots.
  - [ADR-19510](https://github.com/tokuhirom/mutsu/issues/19510) (Proposed, branch
    `perf/flat-instance-layout`): an instance is one allocation.
  - [ADR-12814](12814-concurrency-memory-safety-follows-rakudo.md): concurrency.
  - [ADR-18244](18244-wide-raku-code-floor-staged-structural-plan.md): the staged structural
    plan these rows belong to.

## 1. Context

### 1.1 The gap

bench-class is ~3.8x slower than rakudo 2026.11 on the warm `@section+jit` series. That figure
is from after the ctor kernel (#19508), the polymorphic site IC (#19514) and site-built named
Pairs (#19521).

Per-op costs measured on `main` on 2026-11-29. mutsu is callgrind on a profiling build; rakudo is
warm wall time, loop-subtracted:

| operation | mutsu | rakudo |
|---|---:|---:|
| `Dog.new(name => …, legs => …, breed => …)` | ~16k Ir | ~440 ns |
| method call `$o.m0` | ~5.4k Ir | ~0 (inlined away) |
| generated accessor `$o.legs` | ~1.0k Ir | ~10-70 ns |

#19293's mechanism, the O2 call frame and plan, aims at rakupp:

- ADR-18393 D4 puts a whole `$o.m0` at ≤ 5.5k Ir with today's site layers and ≤ 3k with O2's;
- that is the cost of a generic call done well.

rakudo is not doing a generic call at all on these rows.

### 1.2 What rakudo does (MoarVM spesh)

- **Type facts and guards.** spesh logs the types seen at each bytecode position. It specializes
  a frame for the observed argument types and inserts `sp_guard*` ops that deoptimize on a
  mismatch.
- **Resolved dispatch.** A method lookup on a known type becomes a constant. The call becomes a
  `sp_fastinvoke` of a specialized candidate.
- **Inlining.** Small callees are inlined, accessors above all; `$o.legs` becomes a
  `sp_p6oget_o` at a fixed offset. Deopt can rebuild the inlined frames.
- **Construction.** `new` → `bless` → `BUILDALL` runs a BUILDALLPLAN that spesh turns into
  `sp_fastcreate` plus a sequence of `sp_bind_*` at fixed offsets.
- **P6opaque.** An object is one allocation with fixed slot offsets.

### 1.3 What mutsu's JIT does on the same ops

The JIT (ADR-0004) is subroutine threading plus Tier B inline arithmetic. On the OO ops:

- `CallMethod`/`CallMethodMut` lower to `helpers::call_method`/`call_method_mut`. Each call then
  runs, in Rust:
  - `exec_call_method_site`, with its site lanes and prelude;
  - the site IC probe: a hash lookup keyed by `(chunk address, ip, receiver class)` in the
    per-interpreter `caches`, re-checking the method and write generations and the process-wide
    gates;
  - the plan replay;
  - the binder and the frame (the slot frame where admitted, otherwise the fast binder);
  - the callee body, through its own JIT entry or the interpreter;
  - `hllize_method_return`.
- `MakeNamedArg` is not lowered. It runs through `step` → `exec_one`, and every named argument
  allocates a `Pair` that the callee takes apart again.
- `new` runs the ctor lane (`vm_ctor_lane.rs`), then the ctor kernel (ADR-19399): a key-set match
  over the Pairs, a template clone, `make_instance` (four allocations until ADR-19510) and
  TWEAK through `run_tweak_phase`.
- Nothing is inlined into JIT code. Method kernels (`vm_method_kernel.rs`) take the right bodies
  (closed arithmetic over attributes and accessors), but run them as an interpreted `KOp`
  evaluation behind the IC.

Every answer these paths compute is already memoized: the IC entry, the plan, the accessor lane
entry and the ctor kernel. Each call pays for:

- *finding* the memo: the hash probe and the generation reads;
- *the generic shape around it*: the helper's re-entry, the Pairs, the binder and the frame;
- *the instance layout*: the lock, the `Arc` hops and the allocations.

### 1.4 Deoptimization is an option, not a constraint

Since ADR-19540, deopt is allowed where it is the simplest sound mechanism. Its costs are those in
ADR-19315 §3:

- **its worst risk**: silent wrong answers from an incomplete frame-state map;
- **ongoing cost**: a frame-state description for every op that can sit between guards;
- **testing**: a deopt-stress mode.

So for each stage the question is whether a guard *before* the call's first effect suffices. If
it does, the call can simply be rerun generically, and deopt buys nothing. Deopt earns its cost
only where a specialized region must give up *after* an effect (§3).

## 2. Decision

**The JIT specializes a call op in place.** It emits a guarded fast path built from the memo the
site's IC already holds, followed by the existing generic helper as the fallback.

The guards are checked **before the call has any effect**. A failing guard falls through to the
generic helper on the same operand stack, so the outcome is exactly the unspecialized call's. The
call op is the region, in ADR-19288 D4's sense: a guard failure, or a bail inside an inlined body,
reruns the call from its start. Nothing ever resumes mid-region.

For every shape in D1 that is enough: no stage below needs to give up after an effect, so none
needs deopt (§3 weighs each one). A later stage that inlines non-leaf bodies would need it.

### D1. Which call shapes are specialized

| shape | site | fast path | from which memo |
|---|---|---|---|
| **S1 accessor** | `$o.name` resolving to a generated accessor | guard, then one slot read through a narrow helper | the IC's `Accessor` entry (`(layout id, entry)`) |
| **S2 monomorphic call** | `$o.m(args)` whose IC has one class with a `Plan` | guard, then a direct entry into the plan's frame (slot frame or fast binder), skipping the site lanes, the IC probe and the plan replay; a direct native call when the callee has a JIT entry | the IC's `Plan` entry |
| **S3 polymorphic call** | as S2 with 2-4 classes in the IC | a compare chain over the classes, each arm being S1, S2 or S4 | the IC's entries for the site |
| **S4 inlined leaf** | S1/S2/S3 where the callee body is a *leaf* (D3) | the body lowered into the caller's CLIF under the arm's guard | the plan plus the method-kernel admission |
| **S5 known-class `new`** | `C.new(k1 => v1, …)` with a type-object receiver and literal keys | guard, then a construction kernel chosen for the exact key tuple at compile time; values read straight off the stack; no Pairs | the ctor lane's plan identity and ADR-19399's kernel |
| **S6 named arguments** | `MakeNamedArg` (`readonly: false`, `lazy: false`) | a direct Tier B helper instead of `step`; fused away when it feeds an S2/S5 that accepts unpacked named arguments | none |

These stay on the generic helper:

- a site with five or more classes (megamorphic);
- an `Unplanned` IC entry;
- a site whose IC is empty when the chunk is compiled;
- any shape not listed above.

### D2. The guards

Each specialized arm checks, in this order, with no effect before the last check passes:

1. **Receiver type.** The receiver is a plain `Instance` (not a type object, not a container to
   decontainerize, no sigilless-alias metadata; these are the IC hit's own per-instance checks).
   Its class tag equals the arm's class. For S5 the receiver is the expected type object.
2. **Method-table generation.** The registry's method generation (methods, wraps, MRO, MOP
   `add_method`/`^compose`, augment) and its write generation equal the values the IC entry was
   installed under. This uses the same counters with the same meaning as the IC's hit check
   today: a specialized arm is valid exactly when the IC entry it was built from would still hit.
3. **Plan generation.** For S5 this is the identity of the class's `NativeCtorPlan`, which every
   class-shape mutation drops (ADR-19399 §2). For S2/S4 it is the plan's own registry generations
   (item 2).
4. **Process gates.** These are the latches the IC re-tests on every hit:
   - an accessor-ref request;
   - a user `^find_method`;
   - any wrap chain;
   - `use fatal`.

   For S4 the method-kernel gates are added: `USER_INFIX_DECLS == 0`, kernels enabled, no
   profiler.
5. **Arguments.** S2 compares the type keys the plan was keyed on. S5 runs ADR-19399's
   value-level check (`ctor_kernel_accepts_values`) on the stack values.

The class, the generations and the slot indices are immediates baked into the code. The code does
not read a mutable per-site cell (§5 says why). A guard reads the current generation through the
accessor the IC uses. Stage 2 decides whether that is a direct atomic load of a mirrored counter
or a call to a leaf helper, by measurement.

**Generation granularity.** Stages 1-4 use the existing process-wide generations, so any method
change anywhere invalidates every specialized arm. A program that creates classes in a loop (EVAL,
run-time `require`) would keep failing guards. If stage 0's counters show such churn on a measured
workload, a later stage introduces a per-class dispatch epoch:

- it is bumped for the class and its known subclasses on a method, MRO or wrap change;
- the guard then checks only the receiver class's epoch.

That later stage must show the epoch covers every source the global generation covers. Until then
the global counter, which is already relied on, is the guard.

### D2a. Amendment: the process gates fold into one epoch word (Accepted 2026-11-29)

**Context.** After #19589 and #19608 an S2/S3 arm call cost about 2.6k Ir on bench-class, and
about 0.9k of it was guards and bookkeeping around a ~1.7k kernel. The arm re-asked D2 item 4 one
latch at a time, and the layers under it re-asked several of them again: a user `^find_method`
twice, a wrapped routine three times (once behind the wrap table's lock), the shared-variable
dirty set behind its lock, plus the slot frame's own latches. None of these changes between two
calls unless the program does something rare.

**Decision.** The process-wide latches of D2 item 4 and of the kernel lane are folded into one
process-wide, monotonic word, the **spec gate epoch** (`src/spec_gate.rs`):

1. Every clear-to-set transition of a folded latch increments the word, after the latch is set
   (`Release`). The folded latches are: a user `^find_method`, a user infix operator
   (`USER_INFIX_DECLS`), a lexical operator scope, any `.wrap` table write, a local-read spoiler
   (`LOCAL_READ_SPOILERS`), a rebound `&return`, an atomic variable, and a dirty shared variable.
   A latch that can clear again (a wrap removed, the dirty set drained) is not decremented: only
   the set direction matters.
2. When an arm is built it reads the word (`Acquire`) **before** it asks every folded latch. If
   all are clear it keeps the value; otherwise the arm has no direct path.
3. Facts that are functions of the plan or of the registry are decided at build time too: the
   kernel lane's static admission (lean, not private, no container parameter, no `*%h`, the
   arity) and whether the method was ever wrapped. The registry facts stay valid exactly as long
   as both registry generations are the entry's, and those are still checked per call (item 2 of
   D2, unchanged).
4. Per call, the **direct path** checks: the receiver's class, `epoch == kept`, this
   interpreter's own flags (an accessor-ref request, `use fatal`, `rw` return context, `CALLER::`
   variable bindings), kernels on, both registry generations, and the per-call argument checks.
   It then runs the kernel without re-asking its process gates.

Equal epochs prove no folded latch was set in between, so the answer is the one the per-latch
checks would give. A stale arm is never wrong, only off its direct path; it falls back to the
per-latch arm and then to the generic helper, as before.

**Why it is safe to miss nothing.** The set of folded latches is closed and enumerated in
`folded_gates_clear` (`vm_jit_site_arm.rs`). Debug builds re-ask every folded latch on each
direct call (`debug_assert!`), so a latch that moves without recording the change fails any test
run on a debug binary (the gate's focused runs, `cargo test`). The word only grows, so a missed
*clear* costs speed only.

**Threads (ADR-12814).** The increment is `Release` and the build-time read `Acquire`, so an arm
that reads an epoch also sees every latch set before it. The per-call comparison is `Relaxed`, as
the latches' own per-call loads were. A program that races a declaration against a call on
another thread without synchronization gets either answer, as before.

**This is the guard-hoisting precursor.** A loop-level guard (ADR-19540 stages) can check one word
for all process gates at loop entry and again after any call that may run user code, instead of
re-asking a dozen latches per operation. The registry generations are not folded in this
amendment: they move on ordinary declarations, and the IC's own invalidation contract is built on
them. Folding them is a later decision.

**Alternatives.** Keeping the per-latch checks and only removing the duplicates saves part of the
cost, but gives a loop-level guard nothing to hoist. A per-latch bit mask instead of a counter
would let a cleared latch re-enable arms, but it needs every latch's clear transition to be exact,
which several are not (the wrap table, the dirty set).

### D2b. Amendment: no loop-level guard hoisting yet; the registry generations stay unfolded (Accepted)

**Context.** §D2a called the epoch word the guard-hoisting precursor: a loop would check the epoch
and the two registry generations once at entry, and the arms inside would skip them. Before
building that, the upper bound was measured. A profiling build of `main` (264317e2) with the direct
path's per-call guard removed entirely (the epoch compare, this interpreter's flags, `kernels_on`
and both registry generations; unsound, measurement only) was compared with the same build with the
guard. Callgrind, per warm workload, `(NW=2 − NW=0) / 2`:

| bench | with guard | no guard | upper bound |
|---|---:|---:|---:|
| bench-class | 122.66M | 121.56M | −0.89% |
| method-call | 92.43M | 91.45M | −1.07% |
| poly-call | 100.16M | 99.88M | −0.28% |

That is about 80-100 Ir per direct arm call. Hoisting cannot recover all of it. A hoisted guard has
to be re-checked after every operation that may run user code, because user code can declare an
operator, wrap a routine or write the registry. In all three rows each loop iteration holds at most
one arm call between two such operations: `Dog.new`/`Point.new`, a generic `.chars`/`.push`, or a
`+=` that may reach a user `infix:<+>`. So a sound hoist re-checks as often as the per-call guard
does now, and recovers close to nothing on the target rows.

**Decision.**

1. **No loop-level guard hoisting in this stage.** The per-call guard stays where §D2a put it. This
   is revisited when either condition holds:
   - an arm's call is emitted as native code (S4), so the guard becomes a large share of a call
     that no longer pays for the helper entry;
   - a measured row has two or more arm calls between operations that may run user code.
2. **If hoisting is built later, a guard that fails mid-loop is re-checked, not deoptimized.** The
   loop keeps one "guard verified" bit. The bit is set by a check at loop entry and after every
   operation that may run user code, and it is cleared when that check fails. An arm whose bit is
   clear takes today's per-call path: the per-latch arm, then the generic helper. This needs no
   frame-state map and no deopt. A hoisted guard carries no speculative state across iterations,
   since it only answers whether the next arm call may skip its own checks, and a failed guard
   still comes before any effect of that call (§3). Deopt (ADR-19540) would only add value if the
   loop body itself were compiled on a speculated type, which is a different stage (loop-level type
   speculation).
3. **The registry generations are not folded into the epoch.** The registry write generation
   names a *content*, not a count of writes. A closure created in another interpreter context
   (another thread's routine tables) runs on its creator's tables: they are swapped in and out
   around the call, and the generation returns to its earlier value when nothing was written
   during the call (`routine_context.rs`, `leave_closure_routine_context`). A monotonic word
   would turn each such call into a permanent miss for every arm in the process. That would be a
   speed regression on threaded code that calls such closures in a hot loop, and the per-call
   guard it would save is the bound above. The direct path keeps comparing both generations per call.

**Alternatives.**
- Hoisting to loop entry with a static "this op cannot run user code" classification. Every
  generic call, construction and overloadable operator is in the may-run-user-code class, so on
  the target rows this reduces to the per-call check.
- Folding the generations with a non-monotonic word, restored on the swap's exit. This is
  equivalent to today's write generation plus the epoch, so it removes no load.

Only **leaf** bodies are inlined. A leaf body runs no user code, cannot throw, and has no effect
beyond its result. Admission is a closed op list over the callee's slot-frame body, extending
`vm_method_kernel.rs`'s list (an op not on the list declines):

- parameters, constants, `$!attr` reads of the receiver's scalar attributes;
- generated-accessor reads on `self` or a parameter, which are themselves inlined S1 reads;
- `+ - *`, `**` by a constant 0-30, `.sqrt`, numeric comparisons, `Int`/`Num` as in method
  kernels;
- `~` over operands that are plain `Str` or `Int` values, through the one `str_prim`
  implementation (AGENTS.md "one implementation"). Any other operand type bails, because its
  `.Str` could be user code;
- a call to another leaf (S1/S4) on `self` or a parameter, up to depth 2;
- `return` or falling off the end.

The budget is at most 64 bytecode ops per inlined body (the method kernels' `MAX_KERNEL_OPS`),
depth 2, and a per-chunk cap on inlined bytes, so compile cost stays bounded. Cranelift time is
already 12% of poly-call's run (ADR-19315 risk 5).

**A leaf never needs a frame to be visible.** It cannot throw: an overflow, a non-`Int`/`Num`
operand, a cold attribute site or a non-`Str` concat operand all bail instead. It calls nothing
that could ask for `callframe`, `CALLER::`, `&?ROUTINE` or a backtrace. A bail discards the
partial result and runs the generic call from the same untouched stack, which then builds the
real frame and raises whatever must be raised.

A non-leaf callee is not inlined in these stages. Inlining it would mean reconstructing its frame
for backtraces, dynamic lookups and exceptions, which is deopt (§3). It gets S2's direct call
instead.

bench-class's bodies are all leaves under this policy:

- `describe`: two accessor reads, three `~`;
- `bark`: a constant;
- `full-info`: an inlined `self.describe`, an accessor, two `~`.

method-call's `distance-to` is a leaf as well.

One admission routine decides "is this body a leaf" for both executors:

- the interpreted method kernel (JIT off);
- the CLIF lowering (JIT on).

They do not have separate lists. The lowering calls the same arithmetic and string primitives
(`src/builtins/arith`, `src/builtins/str_prim`), so `make check-prims` keeps holding. The
interpreted kernel and the lowering are two executors of one admitted op list, just as the
bytecode interpreter and Tier A are two executors of one opcode set.

### D4. Construction (S5)

`C.new(k1 => v1, …, kn => vn)` compiles to a run of `LoadConst(ki)`, value, `MakeNamedArg` triples
feeding `CallMethodMut { new }` on a type-object receiver. When the IC/ctor lane holds the class
and ADR-19399's kernel admits the key set, the JIT fuses the run into one specialized op:

1. The guards, D2 items 1-4. The kernel's class-level admission (no BUILD, no user `bless`, …)
   is the plan's, pinned by the plan identity.
2. The kernel is chosen **at compile time for the exact key tuple in source order**, so no
   key-set match runs per call.
3. The value-level check runs on the values in place on the operand stack.
4. Then the kernel's replay: allocate the instance from the template, write each value into its
   slot with its sigil coercion, and run TWEAK steps, if any, through S2-style direct calls to the
   planned submethods.

**Guard-fail path.** The fused op left the keys and values on the stack and built no Pairs. Its
fallback first builds the Pairs exactly as the `MakeNamedArg`s would have, then calls the generic
`call_method_mut` helper. Pair construction from inert keys and plain values is pure and
unobservable, so building the Pairs later is equivalent to building them first. A
`MakeNamedArg` that is readonly, lazy or decontainerizing is never fused.

The forwarding-`new` kernel (#19527, `vm_user_new_forward.rs`) composes the same way: its
replay is S5's step 4 with the extra literal named arguments appended.

BUILD classes stay generic, as ADR-19399 §4 defers them.

### D5. Where the type feedback comes from, and re-specialization

The site IC (#19514) is the only source of type feedback. When a chunk crosses the JIT threshold,
the compiler enumerates the IC entries for each `CallMethod`/`CallMethodMut` site of the chunk.
This needs a per-site index on the IC table, added in stage 1. Each specialized arm is built only
from an entry that would hit right now, so the arm replays exactly what that entry would have
replayed.

The IC is per interpreter, and `CompiledCode`/JIT code is shared across threads. A snapshot taken
on one thread is valid on every thread because its guards are process-wide facts (§2 D2, §3).

Code is never patched. The entry word today only goes `0 → fn` (`vm_jit.rs`), and the JIT module
is leaked, so a finalized function stays valid forever. This ADR adds one more transition:

- **`fn → fn'` re-specialization.** It happens when a chunk's arms have failed their guards on
  N consecutive entries, or when a generic site in it has since acquired a stable IC entry.
- **The cap is at most 2 re-specializations per chunk.** After that the chunk keeps its last
  code.

Stale code is never wrong, only slower: every entry re-checks its guards and falls back. A thread
still running `fn` finishes on `fn`. The leak this adds is bounded by the cap.

### D6. Composition with the existing layers

- **Site IC (#19514).** It stays the interpreter's fast path and the generic helper's. For the
  JIT it becomes the feedback source (D5). Its correctness argument ("an entry answers only what
  its memo would") carries over unchanged to the arms built from it.
- **Method-call plan, slot frame (ADR-18393).** S2 enters the plan's frame through the same
  entry the plan replay uses. It skips only the site layers, the probe and the replay's
  decoding. Frame admission (`FrameNeeds`) is unchanged, and the JIT builds no frame shape of its
  own. Every ADR-18393 stage makes S2 cheaper without changing this ADR.
- **Method kernels.** S4 is their lowering, under one admission (D3). With the JIT off the
  interpreted kernel still runs behind the IC.
- **Ctor kernels (ADR-19399).** S5 replays the kernel, and the kernel keeps every soundness check
  it has. The JIT removes only the dispatch chain, the key-set match and the Pairs.
- **Native kernels (ADR-19288).** These are not changed. Letting a loop kernel call an S1/S4
  arm is a possible later stage, not part of this decision.

### D7. Thread safety (ADR-12814)

- Specialized code reads only:
  - the generations (Acquire loads, or the IC's accessor);
  - the receiver's class tag;
  - attribute slots, under the object's `RwLock`, the same lock as today, through a narrow
    `extern "C"` helper.

  Lock-free slot reads stay out of scope, as ADR-0121 §4 and ADR-19510 leave them: they change
  what a racing reader can observe and need their own ADR.
- Arms are immutable after compilation. There is no mutable per-site cell shared between
  threads, no atomic pointer swap of a plan and no reclamation scheme.
- Re-specialization stores a new entry pointer with Release. A reader either sees the old
  function or the new one, and both are valid forever (leaked module).
- Ordering: a guard is checked before the slot read or the call. If another thread changes the
  class between the check and the call, the call is ordered before the change. That is the
  interpreter IC's linearization today. A program that races a MOP change against a call without
  synchronization gets either answer, as on rakudo.
- Every new helper is `extern "C"` with a `// SAFETY:` comment on its pointer arguments, like the
  existing ones. This adds no `unsafe impl Send`/`Sync` and no `&self → &mut` access.

### D8. Interaction with the flat instance layout (ADR-19510)

This design does not depend on ADR-19510, but its cost targets do:

- **S1 and S4 slot reads.** With an inline `RwLock<AttrMap>` and an inline `SmallVec` of slots,
  a read is the node pointer, a read lock and a load at a fixed index. That is one helper call
  with no `Arc` hop. The JIT does not emit lock code itself, because `RwLock`'s layout is not an
  ABI.
- **S5 allocation.** "Template clone, then write" becomes one allocation plus copying the slot
  words. ADR-19510 D4 (no DESTROY-table insert for a fresh id) removes the sharded-mutex round
  trip.
- If ADR-19510 is rejected or changed, S5's target is the four-allocation one (§4 stage 5).

## 3. Guarded fallback or deopt, per stage

| stage / shape | guarded fallback suffices? | deopt would add | choice |
|---|---|---|---|
| S6 named-arg helper (stage 1) | not a specialization | nothing | plain lowering |
| S1 accessor (stage 2) | yes: the guard precedes the read, which has no effect | nothing | guarded fallback |
| S2/S3 direct call (stage 3) | yes: the guard precedes frame entry; the callee runs its normal frame | nothing | guarded fallback |
| S4 leaf inlining (stage 4) | yes: a leaf has no effect, so a bail reruns the call | nothing for leaves | guarded fallback plus bail-and-rerun |
| S5 construction (stage 5) | yes: the guards and the value check precede the allocation; TWEAK runs as ordinary calls | nothing | guarded fallback |
| non-leaf inlining (not in these stages) | no: an exception, `callframe` or a callee frame in the middle of the inlined body has to see a real frame | inlined-frame reconstruction | deferred; a new stage chooses deopt if a measured row needs it |

So the stages in §4 need none of ADR-19315 §3's pieces:

| deopt piece | needed here? |
|---|---|
| frame-state maps | No. A guard fails before any effect, and a leaf bails with no effect. The generic helper starts from the unchanged operand stack. |
| mid-region resume | No. The region is one call op, and it reruns from its start. |
| inlined-frame reconstruction | No. Only leaves are inlined, and a leaf has no observable frame (D3). |
| code invalidation across threads | No. Code is immutable and leaked; stale code fails its guards and is replaced lazily (D5). |
| deopt-stress CI | Replaced by a guard-stress mode (§6, risk 1) in which every arm fails its guard on the first check. |

## 4. Stages

Each stage is one or more PRs. It is measured with callgrind on a profiling build per the
`perf-tuning` skill, and it lands only when its Ir exit target is met on the micro fixture (a
`benchmarks/` file with the three ops of §1.1, added in stage 0). The bench CI rows are the
close condition (#19537).

| stage | content | exit target (per op) |
|---|---|---|
| 0 | `MUTSU_VM_STATS` counters: spec arms by shape, guard failures, bails, re-specializations. The micro fixture. `MUTSU_JIT_SPEC=off`. | none (measurement) |
| 1 | IC per-site index. `call_method` helper goes straight to the IC replay (no `exec_call_method_site` prelude). `MakeNamedArg` lowered as a direct helper (S6). | `$o.m0` 5.4k → ≤ 4k Ir |
| 2 | S1 accessor arms, mono and poly. Generation load form decided. | accessor 1.0k → ≤ 150 Ir |
| 3 | S2/S3 direct planned calls into the plan's frame. Direct native call to a JIT'd callee. | non-inlined `$o.m0` ≤ 2k Ir (with ADR-18393 stage 2 landed; ≤ 3k without) |
| 4 | S4 leaf inlining under one admission shared with method kernels, `~` included. Bounded re-specialization (D5). | inlined `$o.m0` ≤ 100 Ir; method-call's iteration ≤ 3k Ir |
| 5 | S5 known-class `new` with fused named arguments. Forwarding `new`. TWEAK by direct call. | `Dog.new` (3 named) 16k → ≤ 3k Ir; ≤ 2k with ADR-19510 |
| 6 | Only if stage 0 measures churn: per-class dispatch epochs (D2). | no guard-failure storm on the churn fixture |

After stage 5, bench-class's per-iteration work is about one construction (≤ 2-3k), a few inlined
leaves (≤ 100 each) and the loop. That is the arithmetic behind the ≤ 1.00x rakudo close
condition. If stage 5 lands and a row still trails, the next ADR starts from that row's profile.

## 5. Alternatives considered

- **Full spesh with deopt** (ADR-19315 §3) from the start. Not chosen. Deopt is permitted
  (ADR-19540), but every shape in §4 is reachable with call-boundary guards and leaf inlining,
  which avoid frame-state maps altogether. The deopt machinery is kept for the shape that needs
  it, non-leaf inlining.
- **Mutable per-site cells read by the code** (a V8-style data-driven inline cache, no recompile
  on class change). Rejected. The cells would be shared by every thread running the chunk. Each
  update would need an atomic pointer swap of an `Arc`'d plan, and old plans would need a
  reclamation scheme: new `unsafe`, a new trust-boundary surface (AGENTS.md hard rules) and a
  torn-read hazard. The immutable snapshot plus bounded re-specialization (D5) has none of these.
- **Patching code on invalidation.** Rejected. Cross-thread code patching needs safepoints and
  icache coherence for code another thread may be executing. This is ADR-19315 risk 3.
- **Inlining non-leaf methods now.** Deferred, not rejected. It needs inlined-frame
  reconstruction for backtraces, `CALLER::` and exceptions, which is deopt. It becomes a stage,
  with its own frame-state contract and deopt-stress mode, when a measured row still trails after
  stage 5.
- **Only continuing O2 on the interpreter side** (#19293, ADR-18393). This is necessary but not
  sufficient. Its floor is a generic call (≤ 3k Ir), which reaches rakupp but not rakudo, whose
  calls on these rows are inlined away.
- **A per-call-site ctor cache in the VM instead of in the plan.** ADR-19399 §4 rejected this for
  the interpreter. Here the per-site part is only the *selection* of the plan's kernel for a key
  tuple, baked into code; the kernel and its invalidation stay in the plan.

## 6. Risks

1. **A guard that misses a source of change.** Arms replay IC entries and check exactly the IC's
   guards, which are already the tested contract, so this adds no new set of guards.
   Mitigations:
   - a **guard-stress mode** (`MUTSU_JIT_SPEC=stress`) in which every arm fails its first check
     on every entry, run nightly in `stress.yml`;
   - **differential runs** of `t/` and the whitelisted roast with `MUTSU_JIT_SPEC=off` against on;
   - an **invalidation matrix test**: augment, `add_method`, wrap, MRO change, `EVAL` of a
     subclass and a new `bless`, each applied mid-loop to a hot specialized site, single- and
     multi-threaded.
2. **A leaf admission that admits an op with a hidden effect or user-code hook** (a `.Str`
   override, a coercion). The closed list fails safe. `~` admits only plain `Str`/`Int` operands
   at run time.
3. **Two executors of one admission drifting.** There is one admission routine and one set of
   primitives. A parity test runs every admitted fixture under the interpreted kernel and under
   the lowering.
4. **Compile cost and code size.** There are inline budgets (D3) and a re-specialization cap
   (D5). Stage 0 counts the compile share.
5. **Fused named arguments.** The fallback must build the Pairs identically. Only `readonly:
   false, lazy: false` producers are fused, and the guard-stress mode exercises the fallback on
   every call.
6. **A global generation that churns** (D2): stage 6, gated on measurement.
7. **Interaction with ADR-19510's evolving layout**: the slot read is one helper, so the JIT never
   encodes the layout.

## 7. Open questions

- S3's arm limit (4) and the re-specialization threshold N: both are to be measured in stage 3/4.
- Whether a loop kernel (ADR-19288) should call S1/S4 arms directly, which would let a counted
  loop over objects run without an interpreter dispatch. This is deferred to after stage 5.
- Whether S5 should cover BUILD classes by modelling the build phase. This is deferred, as in
  ADR-19399.
