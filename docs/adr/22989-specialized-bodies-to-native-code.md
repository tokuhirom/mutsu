# ADR-22989: Specialized bodies run as native code with unboxed locals, enter each other directly, and inline small callees

- **Status**: Accepted (2026-12-22)
- Date: 2026-12-22
- Issue: [#22989](https://github.com/tokuhirom/mutsu/issues/22989), for
  [#21074](https://github.com/tokuhirom/mutsu/issues/21074) (Anton's application benchmarks)
- Implements: [ADR-22739](22739-method-level-specializing-tier.md) D3 (the compiler emits native
  code) and its stage S4 (inlining). ADR-22739's D1, D2, D4 (deoptimization semantics), D5
  (invalidation) and D7 (testing) are unchanged; this ADR says how its compiled bodies become
  machine code, how they call each other, and in which order the pieces land.
- Builds on: [ADR-0004](0004-jit-strategy.md) (Cranelift, safepoint polls),
  [ADR-19288](19288-native-int-num-kernels.md) (native int/num kernels, rerun-from-start bails),
  [ADR-22416](22416-loop-kernels-scalar-replace-non-escaping-objects.md) (loop kernels with
  scalar-replaced objects and inlined leaf methods),
  [ADR-19537](19537-jit-specialized-method-calls-and-construction.md) (the spec gate epoch, D2a),
  [ADR-22733](22733-frameless-inline-leaf-methods.md) (leaf bodies, now executed by ADR-22739).
- Related: [ADR-22946](22946-generational-cycle-candidates.md) (the GC
  work that took Trie-creation's GC share down), [ADR-22730](22730-code-layout-for-module-style-workloads.md)
  (code footprint ratchet), #14633 (the sub call floor outside compiled bodies), #22988 (a `try`
  block closes every method-site cache below it).

## Decision question

ADR-22739 stages S0-S3 built the specializing tier as a closed op list (`SOp`) with guards,
buffered effects and resume points, run by a Rust executor. It took the Grid and LeftistHeap rows
to rakudo parity, but each op still costs about 125 instructions, each call between two compiled
bodies still goes through the full plan replay (about 4,900 instructions), and every value is a
boxed, refcounted word. Should mutsu now lower those compiled bodies to Cranelift code with
unboxed typed locals, let compiled bodies enter each other directly, and inline small callees,
as one design delivered in the order below?

## 1. Context

### 1.1 Where the remaining gap is

Wall seconds, PGO build of main 8e8650b7, 4-core container, 2026-12-20 (one session, so the
columns compare):

| script | mutsu | rakudo | rakupp | mutsu / rakupp |
|---|---:|---:|---:|---:|
| 1D-integrals | 10.29 | 7.71 | 4.04 | 2.5x |
| nD-integrals | 1.37 | 2.34 | 0.78 | 1.8x |
| Quantile-regression | 7.60 | 11.85 | 4.39 | 1.7x |
| Trie-native | 4.81 | 2.76 | 2.50 | 1.9x |
| Grid-graph | 8.57 | 11.56 | 9.61 | 0.9x |
| Trie-creation | 24.38 | 25.02 | 44.51 | 0.5x |

Profiling build, 2026-12-22: 1D-integrals' trapezoidal part alone is 12.8 s against rakudo's
5.0 s; the other three rules are at or under rakudo. All four trapezoidal integrands are 2.0-2.8x.

On 1D-integrals mutsu executes 1.85x rakupp's instructions (34.8G vs 18.8G) and pays 1.38x more
per instruction. The callgrind profile is flat: the top function is 2% of the run. Rakupp's top
entries are string compares; it wins by passing its common shapes (plain sub, integer kernels,
loop kernels, a frame pool) straight through narrow fast paths.

### 1.2 What a call and an op cost now

- **Sub call** `$acc = f($i, 1)`: 150 ns vs rakupp 4 ns; about 1,950 instructions, almost all
  in the checks at call entry (each 20-100 instructions: `exec_call_func_op_inner`,
  `set_local_lean`, `rebind_sym`, `any_routine_rewrapped`, read-only and proxy checks).
- **Method call** with a `my` and an attribute: 480 ns vs 17 ns; about 4,700 instructions.
- **Compiled body to compiled body** (micro `tmp/st/inl`, 2026-12-22: a body calling a one-store
  setter costs 8.7k instructions per call, the same body with the store written inline 3.9k):
  the nested call is 4.9k. Per call, measured: the two `run_spec_body` frames 760,
  `try_planned_method_spec` 320, the site IC probe and plan run 220, `spec_call` 130, plan
  replay and `method_call_plan_admits` 180, store commit 85, the routine record for backtraces
  64, and releasing the instance handles the call cloned (refcount drop, recycle probe, cycle
  candidate check) about 600.
- **An op in a compiled body**: about 125 instructions in the Rust executor (fetch, match,
  operand stack bounds, refcount on every push and pop).

### 1.3 Coverage is the first limit, not speed

On the trapezoidal x² integrand only 3,042 calls entered a compiled body; `Region.eval-integrand`
(3,818 calls) and the variable transformers (1,633 calls each) run as frames. The bodies that
were compiled stop at an op and are disabled after 8 stops in a row. The causes found on
2026-12-22:

- `@!stack.tail` (a built-in method on an `@` attribute): the site memo is never filled for an
  attribute receiver, so the body stopped there.
- `$x.get-transform-bounds` compiled as an accessor read in a leaf body: it is a method call,
  and a leaf body cannot make one.
- A `try { }` block sets the dynamic `fatal_mode`, and every method-site cache gates on it
  (#22988): nothing called below a `try` is ever planned, so the compiled caller finds no plan.

Branch `perf/22739-spec-inline` has the first two fixed; the third needs #22988.

### 1.4 What exists to reuse

| piece | where | reused for |
|---|---|---|
| Cranelift module, engine tiers, function numbering | `vm_jit_engine.rs`, `vm_jit_compile::with_engine` | D1: every native body is compiled through it |
| NaN-box word layout and tag tests in CLIF | `vm_jit_tier_b*.rs`, `crate::value::jit_words` | D2: boxing, unboxing, tag guards |
| Typed kinds, typing pass and emitter of loop kernels | `vm_loop_kernel_types.rs`, `vm_loop_kernel_typing.rs`, `vm_loop_kernel_emit*.rs` (`Em`) | D2: int/num/bool/str lanes, overflow checks, compare and branch emission |
| Context with bail, depth and poll counters | `vm_kernel_compile::KernelCtx`, `vm_loop_kernel_compile::LoopCtx` | D1: the native body's context, the same poll interval |
| Object lanes and method inlining from site IC entries | `vm_loop_kernel_call.rs`, `vm_loop_kernel_obj_emit.rs` (ADR-22416, ADR-22539) | D5: resolving a callee at a site and binding its receiver's slots |
| The closed `SOp` list with guards, effect buffering and resume points (`src_ip`, `SpecResume`, loop resume) | `vm_spec_body*.rs`, `vm_spec_exec*.rs`, `vm_spec_run.rs` | D1, D3: the lowering input, and the deopt mechanism unchanged |
| Type feedback per op | `crate::opcode::spec_profile` | D2: kinds of operands, call results and locals |
| `MUTSU_SPEC_STRESS`, `MUTSU_SPEC_TIER=why`, `MUTSU_SPEC_TIER=off` | `vm_spec_tier.rs` | D7: every stage runs under them |

## 2. Decision

### D1. The lowering unit is a compiled `SpecBody`

A `SpecBody` that has run 200 times through the Rust executor without a stop is lowered to one
Cranelift function:

```text
extern "C" fn(ctx: *mut SpecCtx, buf: *mut SpecBuf) -> u32   // status: Done, Bail, Resume, Err
```

- The input is the `SOp` list, not the bytecode. It is already the closed list, with every guard
  placed, every effect buffered and every resume point (`src_ip`) recorded. Lowering it keeps one
  source of truth for what a compiled body may do: an op the Rust executor runs, the native body
  runs, with the same guards.
- Every `SOp` has either a native emission or a call to a shim that runs the executor's own arm
  for that op on the operand stack held in `SpecBuf`. Coverage grows by ops: the first lowering
  is all shims (threaded code), and each later stage replaces shims with emissions.
- `SpecBuf` holds the operand stack, the `my` locals and the buffered stores as owned words, in
  the layout the executor already uses (`SpecStack`, `SpecStores`), so a shim and the native code
  read the same memory.
- The Rust executor stays: it runs a body until it is lowered, runs everything when
  `MUTSU_SPEC_NATIVE=off`, and is the reference the native body is compared against (D7).

### D2. Typed SSA values and unboxed locals

- At lowering, each stack slot and each `my` local gets a kind from the entry tuple, the op's
  feedback and the op's own result type: `i64` (small `Int`), `f64` (`Num`), `bool`, an instance
  pointer of a known class layout, or a boxed word.
- **Attribute access keeps the executor's synchronization.** An object's attributes live behind
  its own `RwLock<AttrMap>` (`InstanceAttrs::peek` takes the read lock, every store the write
  lock). A native attribute read takes the same read lock, reads the slot at the layout's offset
  and clones the word before releasing it; a native store is a buffered store committed through
  the same write path the executor commits through (`commit_spec_stores`). Only the slot lookup
  (the attribute-site cache probe) becomes a constant offset; no lock is removed.
- A typed value comes from a guard (a tag test, a class/layout compare) or from an op whose
  result kind is fixed. After it, the following ops use the typed form: `Arith`/`NumCmp`/`Truthy`
  on `i64`/`f64` as Cranelift instructions with overflow checks, attribute reads and stores as
  loads and stores at the layout's slot, `Index` of an untyped array as a bounds-checked load.
- A `my` scalar whose every store has one kind is a Cranelift `Variable` of that kind. It is
  boxed only when it leaves the body: at a resume point, at the return, or when passed to a shim
  or a call that takes a boxed word.
- **Borrowed handles.** A value used only as a call receiver, an attribute read or a type test
  is not cloned when nothing can drop it while it is used:
  - a value `SpecBuf` owns (an argument, a `my` local, an operand already on the stack) may
    always be borrowed: only this body's own ops can overwrite those slots, and the lowering
    knows where they do;
  - a value read from an attribute may be borrowed only while
    `container_lock::multi_mutator_threads_live()` is false, the sticky flag that is set before
    the first thread that can run user code is spawned (the gate the container locks already
    use, ADR-0068). With one mutator thread, only this body can write the attribute, and its
    stores are buffered until a commit. Once the flag is set, an attribute read clones under the
    read lock as above, because another thread can store to the attribute and drop the old value
    at any moment, between any two instructions of this body. The lowering emits both forms
    and the entry picks one by the flag. The first thread can be spawned in the middle of a
    body, by a call, a shim, a callee finished on the frame or a poll, so the choice is
    re-checked at every point where the spec gate epoch is re-checked (D4): spawning the first
    mutator thread bumps the epoch (`note_mutator_thread_spawned` advances it), and a body that
    sees a changed epoch after such a point resumes there on the frame (D3). No borrowed
    attribute value is live across that point anyway (a borrow ends at every call, shim and
    poll), so the resume loses nothing and the rest of the call runs with clones.
  A borrow ends at the next effect (store commit, call, shim that may run user code, safepoint
  poll); a later use reads the value again. This removes the refcount traffic of §1.2's last
  item (about 600 instructions per nested call) in single-threaded programs and on the owned
  values of every program.
- An overflow, a failed tag test or a failed layout compare is a guard failure (D3).

### D3. Deoptimization is the existing resume, unchanged

- Before the body's first effect, a failing guard returns `Bail`: the caller reruns the call on
  the frame, as the executor does today.
- After an effect, a failing guard boxes the live typed values into `SpecBuf` (operand stack and
  locals, by the kinds the lowering assigned) and returns `Resume` with the op's index. The Rust
  side builds the same `SpecResume` it builds today, and the slot or lean frame continues at
  `src_ip` (ADR-22739 D4). The loop resume (`gather_for_loop_resume`) is reused the same way.
- The frame-state map at each op is computed at lowering from the `SOp` stack effects
  (`stack_effect`), which already decide the executor's stack depth at every op. No new map
  format, no new resume path.
- The 8-stops-disable rule and its counters apply to the native body as they do to the executor.

### D4. One cheap entry protocol between compiled bodies

- **Compiled caller to compiled callee.** At lowering, a `Call` site whose site IC entry is a
  monomorphic plan for a callee with a lowered body (or one lowered later: the site holds a
  patchable callee slot in `SpecCtx`, filled at entry, not a code patch) becomes a direct native
  call: arguments are written to the callee's `SpecBuf` slots, the callee's function is called,
  its status is handled. What `replay_method_call_plan`, `method_call_plan_admits` and
  `try_planned_method_spec` check per call is checked once at lowering or once per caller entry
  against the class guard and the spec gate epoch (ADR-19537 D2a).
- **The routine record.** A compiled body that calls pushes a fixed-size record (method, receiver
  handle, source line) on a per-interpreter stack instead of a routine frame; backtraces and
  `callframe` read it. Bodies that need more of their frame (`CALLER::`, `&?ROUTINE`, symbolic
  lookup) are not compiled now and stay excluded.
- **Interpreter or JIT caller to a compiled body.** The checks at the top of
  `try_planned_method_spec` (tier enabled, lean plan, no container parameters, gates, entry
  tuple, argument proof) fold into one entry word per (plan, entry tuple), compared once per call.
- **Epoch.** The callee entry, and the return of every call, shim that may run user code,
  `spec_finish_callee` and poll, compare the spec gate epoch; a changed epoch resumes at that
  point (ADR-22739 D5). The epoch also advances when the first mutator thread is spawned, which
  is how a body running in its borrowing form (D2) leaves it.
- **What the caller does with the callee's status.** Before a direct call, the caller commits
  its buffered stores (as `spec_call` does now, so the call is the caller's first or a later
  effect) and puts the arguments into the callee's `SpecBuf`, which owns them from then on. They
  are moved, except that a caller past its first effect clones them and keeps its own copies, so
  that it can resume at its `Call` op if the callee bails.
  - `Done`: the result word is moved from the callee's buffer to the caller's stack; the callee's
    buffer is empty (its `Ret` moved the result out and dropped the rest).
  - `Bail` (the callee failed a guard before its first effect, so it changed nothing): the call
    did not happen. The callee's buffer is dropped (its owned words released). The caller
    handles it as its own `Call` op failing: past its first effect it resumes at that op with
    the receiver and its kept copies of the arguments on its stack, and the frame makes the call
    generically; before its first effect it bails as a whole.
  - `Resume` (the callee stopped after an effect): the callee cannot be rerun. The caller calls
    the shim `spec_finish_callee`, which builds the callee's frame from the callee's buffer
    exactly as the Rust side does for a top-level resume (`apply_spec_resume`), runs it to its
    end on the frame, and returns its result or error. The callee's buffer is consumed by that
    frame. The caller then continues after its `Call` op as for `Done`, re-checking the epoch and
    ending every borrow, because the callee's frame may have run any code.
  - `Err`: the callee raised. Its buffer is dropped. The caller drops its own buffer and returns
    `Err` with the same error, which is what the executor does with a callee's error today
    (`RunEnd::Err`: the error is the call's result; stores already committed stay committed).
    A body with a `CATCH`/`CONTROL` handler or a `try` is not compiled now, so no compiled caller
    has to handle an error itself.
- **Depth and polls.** A direct call does not go through the interpreter's call boundary, so it
  does its checks itself, as the native int kernels do (ADR-19288, `KernelCtx`): `SpecCtx` carries
  a depth counter and a depth limit computed once per top-level entry from the native stack
  headroom (`native_stack::headroom_bytes`, ADR-0100). A direct call past the limit returns
  `Bail` (before the callee's first effect), so the caller's frame makes the call generically and
  the interpreter's own boundary raises ADR-0100's catchable error. Each direct call and each
  loop back-edge counts down the same 4,096-step poll counter as the kernels and runs the
  ordinary safepoint poll at zero; a poll ends every borrow.
- The sub call floor outside compiled bodies (1,950 instructions for `f($i, 1)`) stays with
  #14633. A sub, pointy block or closure the tier compiles (ADR-22739 D1) enters through this
  protocol like a method.

### D5. Inlining small callees

- At lowering, a direct call (D4) whose callee body has at most 48 ops, no loop, and only calls
  that are themselves inlinable or direct, is inlined: the callee's ops are lowered in the
  caller's function, its parameters bound to the caller's SSA values and its receiver's
  attribute reads typed by the receiver's guarded layout. Depth limit 3; one callee at most 4
  times per caller.
- **Single-frame inlining first.** A callee is inlined only when every guard it has precedes its
  first effect. Its failing guard then means "the call did not happen": the caller resumes at
  its own `Call` op with the arguments on its stack, and the frame makes the call generically.
  This covers getters, setters, `elems`/`tail`-style delegates and arithmetic helpers, the
  shapes of the Trie, heap and NIntegrate callees measured in §1.2-§1.3.
- **Multi-frame inlining second** (ADR-22739 S4 proper). A callee with a guard after an effect
  is inlined with a two-level resume: the native code boxes both frames' state, and the Rust side
  builds the caller's frame paused at its call and the callee's frame at its op, outermost
  first, so backtraces and `callframe` see the frames the interpreter would have.
- Pure leaf closures (`LeafOp`, `vm_spec_leaf_closure.rs`) and accessor reads are inlined from
  the first inlining stage; they are already frameless.

### D6. Invalidation, threads and the collector

- Code is never patched. A lowered body is owned by its plan's `SpecCell` and dropped with it
  when the registry generation drops the plan. Stale code fails its epoch or class compare and
  resumes.
- A native body is immutable and shared. `SpecCtx` and `SpecBuf` live on the native stack of
  the calling thread. Attribute access takes the object's lock as the executor does (D2), and an
  attribute value is borrowed only while no second mutator thread has ever been spawned (D2);
  values `SpecBuf` owns are private to the thread.
- The cycle collector counts handles held outside the heap as roots by their counts; the owned
  words in `SpecBuf` are such handles. Borrowed handles are not counts, which is why they end
  before any point where a collect can run.

### D7. Testing and switches

- `MUTSU_SPEC_NATIVE=off`: the Rust executor only. `MUTSU_SPEC_INLINE=off`: no inlining.
  `MUTSU_SPEC_BORROW=off`: every read clones.
- `MUTSU_SPEC_STRESS=1` makes every lowered guard fail once, as it does for the executor. CI runs
  `t/` and the whitelisted roast under it at each stage.
- A three-way comparison on `t/` and the fixtures: executor only, native, native with inlining;
  output must be byte-identical.
- A debug-build check (`MUTSU_SPEC_VERIFY=1`, sampled): the call is also run through the
  executor on a deep copy of the receiver, and the result and the receiver's attributes must
  match. Running a call twice duplicates its side effects, so the check covers only bodies whose
  every effect lands on the receiver: no `Call`, `CallValue`, `CallAttrCode`, `New` or `Make`
  op, no shim marked as able to run user code or I/O, no store through an attribute that holds
  another object. Other bodies are covered by the three-way comparison above.
- A thread test: a compiled body in its borrowing form calls a callee (directly, and through a
  shim and a finished-on-frame callee) whose body runs the program's first `start`; the started
  thread stores to the caller's attributes in a loop while the caller keeps reading them. It must
  resume at the return and never read a borrowed attribute afterwards (run under ASan/Miri-style
  checks in the debug build and many times under `MUTSU_SPEC_STRESS=1`).
- `MUTSU_SPEC_TIER=why` also prints lowering declines (the op that has no emission and why).
- Each stage lands with ecosystem ledger parity and the footprint ratchet (ADR-22730).

### D8. Out of scope

- The wasm build has no Cranelift JIT; it keeps the Rust executor (N0 and N1 still apply there).
- On-stack replacement into a running mainline loop (ADR-22739 D8).
- Escape analysis beyond what loop kernels do (ADR-22416); a virtual object inside a lowered
  body is a later decision from measurement.
- Retiring the method kernels, the leaf closures or ADR-22733's paths: decided after N5 by
  measurement under the footprint ratchet.

## 3. Stages

No stage stops the work when it misses its expected effect; the improvement lands and the next
stage starts. A stage is dropped only if it measures near zero or its regression risk outweighs
the gain.

| stage | content | expected effect (basis) |
|---|---|---|
| N0 | Coverage: `@!attr` built-in methods, accessor ops that turn out to be calls, plans resolved for sites the frame never planned, and #22988 (`try` closing the site caches). The entry word (D4, interpreter side). Rust executor only. | 1D's hot methods (eval-integrand, transformers, bounds) run compiled instead of as frames: lean frame ~8-10k instructions per call vs 2-5k compiled (§1.2). 1D trapezoidal -20 to -30% |
| N1 | Direct compiled-to-compiled calls in the executor (D4 caller side, routine record). | Nested call 4.9k → about 1.5k (the replay, admission, entry checks and IC probe of §1.2 go). Trie-creation, Grid, heap fixture, 1D: -5 to -15% |
| N2 | Cranelift lowering, all ops through shims, plus native control flow, `Const`, `Param`, `LocalGet`/`LocalSet`, `Attr`, `Ret`. | Op cost 125 → about 30 instructions where shims remain, single digits where emitted. Spec-heavy fixtures -15 to -25% |
| N3 | Typed SSA and unboxed locals (D2), native arithmetic, compares, attribute slot loads and stores, borrowed handles. | Numeric method bodies (NIntegrate's transforms, Quantile's loops through methods) at loop-kernel speed; the 600-instruction handle release per call goes. 1D, nD, Quantile: the main step toward rakupp |
| N4 | Single-frame inlining (D5 first part), leaf closures and accessors inlined. | Getter/setter/delegate calls cost nothing beyond their ops. Trie, heap, Grid, 1D bounds lookups |
| N5 | Multi-frame inlining (ADR-22739 S4), then the close measurement: the §1.1 rows against rakudo and rakupp, and which older tiers are now redundant. | ADR-22739 S5: all rows ≤ 1.0x rakudo; rows vs rakupp reported |

**What N3 should bring against rakupp, roughly.** Assumptions (stated so they can be checked
as stages land): after N0, about 60% of 1D-integrals' instructions are inside compiled bodies
(today far less: §1.3); N0 and N1 together remove about 25% of the instructions (frames replaced
by compiled bodies, nested calls 4.9k → 1.5k); N2 cuts the in-body cost about 3x (125 → ~40
instructions per op, most ops still shims); N3 halves the in-body cost again (native arithmetic,
compares, slot loads, no refcounts on unboxed and borrowed values); the code outside compiled
bodies (built-in methods, `.map` closures, hashes, junctions, `sprintf`) is unchanged. Starting
from 1D's 2.5x rakupp wall (§1.1):

| row | today vs rakupp | after N0+N1 | after N2 | after N3 |
|---|---:|---:|---:|---:|
| 1D-integrals | 2.5x | ~1.9x | ~1.4x | ~1.1-1.2x |
| nD-integrals | 1.8x | ~1.5x | ~1.25x | ~1.0-1.1x |
| Quantile-regression | 1.7x | ~1.5x | ~1.3x | ~1.1-1.2x |

nD shares 1D's module and rules; Quantile's share inside method bodies has not been measured yet
(its hot path is partly in list built-ins), so its column is the least certain. Passing rakupp
on these rows needs N4 and the outside-body costs (#14633's call floor, #22833's `.map` fixed
cost) as well; the ADR does not claim N3 alone gets there. Each stage reports the measured
column against this table.

**Measured after N0 (2026-12-22).** PR 23000 (#22988 and the three coverage items) and PR 23002
(#22977, the D4 depth guard on the interpreter side) landed N0. On the 1D trapezoidal rule,
callgrind with a warm precompilation cache gave these instruction counts (main before → after):

- x²: 7.73G → 5.36G (-31%)
- 1/√x: 6.97G → 5.22G (-25%)
- exp(-x²): 10.96G → 10.54G (-4%)
- sin²x: within its ±10% run-to-run spread

Nearly all of the gain is from the site caches no longer being closed below `try`, not from more
compiled bodies. Compiled-body entries stayed at about 3,000. The assumption above (60% of 1D
inside compiled bodies after N0) does not hold. Of the 4.9G left in x² (0.44G of the 5.36G is
module load), about 120k method calls cost about 40k instructions each. That cost is mostly
generic work: hash construction, named-argument calls, junctions
(`%orig-bounds.values.flat(:hammer).any ~~ Callable:D`) and `.flat`. The VariableTransformer
methods' compiled bodies stop at their first op. `eval-integrand` runs only about 3.8k times and
stays on a full frame because of `@point is copy`. Admitting it is worth about 1% and was left
out.

**N1 folded into N2.** Re-measuring the nested call (micro `c1` vs `c5`, about 5.2k instructions
per nested compiled call) split it as follows (instructions per call):

| part | instructions |
|---|---:|
| `replay_method_call_plan` outside the callee | ~100 |
| the callee's `try_planned_method_spec` checks and routine push | ~650 |
| the callee's `run_spec_body` (locals array, `SpecStack`, loop state) | ~1,200 |
| the caller's `spec_call` bookkeeping (named arguments, site entry, argument keys, source line, arg-source slots) | ~600 |
| releasing instance handles | ~800 |
| the caller's own op dispatch | the rest |

None of these is the replay that N1 was to remove, so N1 in the executor would save about 10%,
not 4.9k → 1.5k. The direct call (D4) is therefore built in N2, where the callee's entry, buffer
and checks are native and the call itself is the saving. The entry word moves with it. The
expected effects become:

| stage | content | expected effect |
|---|---|---|
| N2 (with N1) | Cranelift lowering through shims, native control flow and the simple ops of N2 above, direct native calls with the routine record and the entry word | Spec-heavy fixtures (Trie, heap, Grid) -20 to -30%. 1D: small, since most of its cost is outside compiled bodies |

Updated estimates against rakupp, given the measured N0 effect (1D's trapezoidal rule was most
of its total):

| row | before N0 vs rakupp | after N0 (estimate from trapezoidal Ir) | after N2 | after N3 |
|---|---:|---:|---:|---:|
| 1D-integrals | 2.5x | ~1.8-1.9x | ~1.7x | ~1.5-1.6x |
| nD-integrals | 1.8x | ~1.5x (not measured) | ~1.4x | ~1.3x |
| Quantile-regression | 1.7x | unchanged (no `try` on its hot path) | ~1.5x | ~1.3x |

Passing rakupp on 1D and nD now depends mostly on the generic costs outside compiled bodies:
hashes, named arguments, junctions, and the call floor (#14633). Those belong to other work, not
to this ADR. The N3 column is lower than the first estimate for the same reason.

N0 and N1 change only the Rust side and pay on their own; they also make the bodies that N2
lowers the ones that matter. N2 is the first Cranelift stage and is mechanical (shims); N3 is
where the unboxed values pay. Inlining (N4) comes after N3 because an inlined callee is only
cheaper than a direct call once both are native.

**N4 as built (2026-12-31, #22733).** `vm_spec_native_inline.rs` chooses the callees and
`vm_spec_native_callee.rs` emits them. A callee is inlined when its call site has settled on one
plan, its body has at most 48 ops and no loop or call, and it stores into no attribute, or into
one as its last effect (a setter). One failed check anywhere in it makes the call again in full,
so no resume is needed. The generated accessors are read by a helper from native code. Nested
callees (a callee that itself calls) and callees with `$!x++` are left for N5. At most 16 calls
are inlined per body; a site that fails more than a quarter of its runs is given up.

| Caller's body, instructions per run (callgrind) | before | after |
|---|---:|---:|
| `self.add(1) + self.add(2)` (`$!w + $x`) | 6,281 | 4,058 |
| `self.set(3); self.set(4)` | 9,071 | 5,527 |
| `self.cond(1) + self.cond(5)` (`$x > 2 ?? $!w !! $x`) | 6,521 | 3,797 |
| `self.ret(1) + self.ret(5)` (`return $x if $x > 2; $!w`) | 8,328 | 4,853 |

The Anton programs (1D, nD, Classification) do not change beyond their noise.

About 3,000 of each row is the `for` loop and the caller's own entry, so an inlined call costs a
few hundred instructions, against 1,600 before. Most of what is left is the per-call checks of
the registry generation, the class and the entry gates, and the attribute's read guard.

Memory: an inlined call keeps a compiled copy of its callee (a few hundred bytes to 4 KB) and its
native code, for as long as the caller's compiled body lives.

## 4. Consequences

- A second executor for the same `SOp` list. Every new `SOp` needs an emission or a shim; a shim
  is one line (the executor's arm), so coverage never lags the executor.
- Native code size grows with the number of lowered bodies (dozens per benchmark, about 1-4 KB
  each). The footprint ratchet (ADR-22730) watches it.
- Compile time: Cranelift compiles a 100-op body in well under a millisecond (measured for loop
  kernels of similar size); lowering happens once per plan and generation.
- The call protocol of D4 makes a compiled body's callee frames records, not routine frames;
  code that inspects frames sees what it sees for slot frames today.

## 5. Alternatives considered

- **Keep the Rust executor and only speed up its dispatch** (computed goto, fused ops). The op
  cost could fall from 125 to perhaps 60 instructions, but values stay boxed and refcounted, and
  the 1D/nD/Quantile gap to rakupp is in exactly those costs (§1.1: 1.85x instructions and 1.38x
  per instruction).
- **Lower from bytecode, as ADR-22739 D3 first described.** It would repeat the work of choosing
  guards, effect order and resume points that the `SOp` compiler already does and tests. Lowering
  the `SOp` list keeps one definition of a compiled body.
- **Extend the loop kernels to whole methods.** Loop kernels rerun from the start on a bail and
  have no resume after an effect; methods with calls and stores need the resume the spec tier
  has. Their typing and emitter are reused instead (§1.4).
- **Inline first, then go native.** Inlining in the executor saves only the call overhead that
  N1 already removes, and multi-frame resume is the riskiest piece; it is safer once the native
  body and its maps are established.
- **Cut the general call floor first** (#14633's plain-call shape). Worth doing and in progress
  in its own thread, but it does not reach the per-op and boxing costs inside bodies.

## 6. Risks

- **Wrong answers from a resume with the wrong state.** The maps come from the same stack effects
  the executor uses, and N2 starts with every op a shim, so the native and executor states are
  the same memory. The stress mode, the three-way comparison and the sampled verifier run at
  every stage.
- **Refcount errors from borrowed handles** (leaks or use after free). Borrows end at every
  effect, are switchable (`MUTSU_SPEC_BORROW=off`), and the debug build checks the counts of
  borrowed values at each borrow end.
- **Regressions on code that runs fine today.** The Rust executor and the frames stay; each
  piece has a switch; a body that stops 8 times is disabled as now.
- **Debuggability.** Native bodies are harder to step through. `MUTSU_SPEC_NATIVE=off` and the
  `why` output narrow a failure to the executor or the lowering, and to the op.
- **I-cache pressure** (1D already pays 1.38x per instruction). Lowered bodies replace the
  executor's interpretive loop for hot code, which should shrink the hot code footprint; the
  ratchet measures it.

## 7. Open questions

- Whether N3's typed values should also cover `Str` (rakupp's top costs are string compares;
  mutsu's `Str` is an `Arc<StrBody>`), or leave strings boxed until a row shows the need.
- Whether the routine record (D4) can serve `callframe` fully, or a body that is observed by
  `callframe` must be excluded from direct calls.
- The inlining size limit (48 ops) and depth (3) are first guesses; N4 measures them.
