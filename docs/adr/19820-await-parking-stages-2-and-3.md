# ADR-19820: How ADR-17790's stages 2 and 3 park an `await` (resume records for loops and `try`; trampolined Raku calls, amending ADR-0100)

- **Status**: Accepted (maintainer decision 2026-12-02, on #19831: as recommended). §3's mechanism
  for stage 3 is replaced by §5's amendment (frame-chain replay, Accepted 2026-12-02); the ADR-0100
  amendment is deferred
- **Deciders**: tokuhirom, Claude
- **Context**: [#19820](https://github.com/tokuhirom/mutsu/issues/19820) carries the remaining stages of
  [ADR-17790](17790-await-parks-a-heap-continuation.md). Stage 1 (#19828) parks an `await`
  executed by a `start` body's *own* frame. Its blocking fallback still covers an `await`
  inside a loop, a `try`, a nested block, a called routine, a callback or JIT code.
- **Would amend**: ADR-17790 §5 stage 2's mechanism (§2 below);
  [ADR-0100](0100-deep-recursion-raises-on-native-stack-headroom.md) (§3: Raku-to-Raku
  recursion becomes heap-bounded, with a catchable cap).
- **Related**: [ADR-0004](0004-jit-strategy.md) (J2 whole-body and J4b hot-range entry),
  [ADR-11678](11678-gather-is-a-deferred-seq-source.md) (the gather coroutine and its
  resume records), [ADR-17392](17392-user-thread-stacks-grow-in-segments.md),
  [ADR-19540](19540-deoptimization-is-not-ruled-out.md).

## 1. What stage 1 left, and what was found

ADR-17790 §5 wrote stage 2 as "loops, `try`/`CATCH`, `given`, `do` and scope blocks stop
nesting `run_range`", and stage 3 as "Raku-to-Raku calls push a heap frame (a trampoline)".
Designing them turned up three facts the ADR did not weigh.

1. **The JIT's hot-loop entry is per range.** ADR-0004 J4b compiles a loop body because
   every iteration enters it through `run_range` (`run_range_polled` →
   `vm_jit::try_enter_range`). A dispatch loop that runs iterations in-frame removes that
   entry point, so converting loops for every frame is a JIT redesign as well as a VM one.
2. **The resume records already exist.** The lazy `gather` coroutine already suspends inside
   loops and `try`, through `ForLoopResumeState` (`List`, `IntRange`, `LazyGather`,
   `CStyleLoop`, `TryCatch`, `SunkPipe`). Each loop op records its iteration state on the
   suspend signal and chains the state of the loop nested in it (`inner`). The records are
   exact for a statement-level suspension in `for` and `try` (checked against raku). They
   are inexact in two places:
   - `while`/`loop` defer to the next iteration boundary (`gather_suspend_pending`). That is
     sound for gather, which may over-produce, but an `await` must stop exactly where it is.
   - A suspension in the middle of an expression loses the body-relative operand stack, so
     the rest of the iteration is dropped (#19830).
3. **Call boundaries are large.** The ten native-stack guard sites (ADR-17392 D2) are entry
   points with their own prologue and epilogue: binding, phasers, wrappers, `callsame`,
   return-type checks and the caller writeback. They span about 11.6k lines
   (`vm_call_fast`, `vm_call_light*`, `vm_call_named_inner`, `vm_closure_dispatch`,
   `vm_method_dispatch`, `vm_method_lean_frame`, `vm_method_slot_frame`, and the TRIR
   tier's `exec_call`/`gen_link`).

## 2. Decision A: stage 2 parks through resume records, not in-frame loops

### 2.1 Candidates

- **(A) Resume records.** Loops and `try` keep nesting `run_range`. The `await` park signal
  rides the existing resume records, made exact for `await`:
  - the resumed iteration re-runs the `await` op itself, not the op after it;
  - the `await`'s arguments are re-pushed after the loop recomputes its `stack_base`.

  Parking is allowed only where every construct between the task-root frame and the `await`
  can resume exactly. A barrier count decides this: nested ranges entered vs. resume-capable
  ranges entered, both relative to the task root, plus the same call depth and the same
  `CompiledCode`. Initially the capable constructs are `for` over lists and ranges, and
  `try`/`CATCH`. Only a statement-level `await` parks: its loop-relative operand stack may
  hold nothing but the `await`'s arguments. Inside a parkable task root's own frame, loops
  skip the JIT range entry. Every other frame and loop keeps the JIT.
- **(B) In-frame loops and `try` for every frame.** This is ADR-17790 §5 as written: the
  dispatch loop runs iterations itself, from loop records in the frame, and the JIT range
  entry is redesigned around them.

### 2.2 Comparison

| | (A) records | (B) in-frame |
|---|---|---|
| `unsafe` | none | none |
| Size | about 1-2 days: one arm per capable loop kind plus the barrier count | weeks: the `for` op family alone is about 3k lines (write-backs, `is rw` params, labels, collected values, live arrays) |
| Hot path | one counter increment and decrement per nested range; no JIT change outside parkable task roots | every loop's iteration path rewritten; the JIT range entry redesigned |
| Coverage | statement-level `await` in `for`/`try` | any `await` in any in-frame construct |
| Mechanisms | one: gather's records, hardened, which also fixes #19830 | a new one; gather's records are retired into it afterwards |
| Risk | a construct missing from the barrier count would park unsoundly; mitigated by an allow-list (only listed constructs count as capable) | a broad semantic surface; regressions surface in roast, deterministically |

### 2.3 Decision (proposed)

**(A), and (B) is re-evaluated together with stage 3**, which has to restructure the
dispatch loop anyway (§3). The two gaps of (A) are `while`/`loop` and mid-expression
`await`. Each closes by making the record exact: an exact body ip for `CStyleLoop`, and the
body-relative operand stack carried in the record. Each of those is a slice on its own, and
each also fixes the same gap in `gather`.

## 3. Decision B: stage 3 trampolines Raku calls, and ADR-0100 becomes heap-bounded

### 3.1 Design

1. **A heap frame per Raku call.** In a task root's dispatch loop, a call op for a compiled
   sub, method or closure does not recurse into the callee's body loop. It runs the entry
   point's *prologue* (binding, `ENTER`, wrapper selection), pushes a frame record
   (callee code, ip, the frame's stack base, and an *exit record*: everything the
   epilogue needs), and continues the same loop in the callee. At the callee's end, or on a
   control signal its frame owns (`return`, `leave`, `succeed`, `fail`), the loop runs the
   epilogue from the exit record, pops the frame, pushes the result and continues the caller
   at the op after the call. An error unwinds frame records, running each epilogue's error
   path.
2. **Entry points move one at a time.** Each of the ten guard sites splits into an enter
   half and an exit record. A site not yet split stays a barrier: its call recurses
   natively, and an `await` below it blocks. The first is `call_compiled_closure_in_unit`
   (closures, `start` bodies), then `call_compiled_function_named_inner` (named subs), then
   the method entries.
3. **The JIT.** A JIT chunk that makes a call is a barrier until its call shim returns a
   *call request* to the trampoline instead of recursing. Because (1) runs only inside a
   task root at first (a parkable `start` body and the frames it calls), the JIT stays
   untouched for the rest of the program. Extending the trampoline to every frame is a
   later decision, taken with the bench series.
4. **ADR-0100 amended: heap-bounded Raku recursion with a catchable cap.** A trampolined call
   consumes no native stack, so ADR-0100's headroom check no longer bounds it. The frame
   chain gets its own cap: a frame count sized to today's depth on a 256 MiB stack in a
   release build. Reaching it raises the same `X::AdHoc` "Too deep recursion (out of stack
   space)", so `try` still contains it and the `docs/security.md` rule for recursion sized
   by untrusted input still holds. Native recursion that is not a Raku call (regex, value
   drops, barrier sites) keeps ADR-0100's headroom check and ADR-17392's segments unchanged.

### 3.2 Pros

- An `await` in any Raku routine a `start` body calls parks: the `Async::Workers` shape, a
  nested `await start {}` chain, and the #19504 table's depth-300 case on a handful of
  threads.
- It is the design ADR-0100 named "the only one that would match rakudo": deep Raku
  recursion is bounded by memory and a cap, not by the native stack.
- A frame record is the natural place for the cycle collector to see a parked task
  (#19819, with #10779's small task context).
- It needs no `unsafe`.

### 3.3 Cons and risks

- **Size.** Each entry point's epilogue becomes data. Phaser order, wrapper chains,
  `callsame`/`nextwith`/`samewith`, `return-rw`, the caller writeback, and the `let`/`temp`
  restore all have to survive the split. roast `S04-phasers`, `S06-*` and `S12-methods`
  cover them densely, so a mistake shows up as a deterministic failure, not a flake.
- **Two call paths during the migration.** Inside a task root a trampolined call and a
  native one coexist until every entry point has moved. That is a dual mechanism, bounded
  by the plan to move every site. Restricting the trampoline to task roots keeps the rest of
  the program on the proven path meanwhile.
- **Performance.** Inside a task root, calls take the trampoline. It must be measured
  against the native path (the bench series plus a `start`-heavy row) before the
  restriction to task roots is lifted.
- **The JIT.** Callers in JIT code stay barriers until the shims change, and the shims are
  ADR-0004's territory.

### 3.4 Alternatives

- **Stackful coroutines** (ADR-17790 §3(b)): rejected there, for `unsafe` and pinning.
- **Trampolining every frame from the start**: maximal coverage, but it puts the hot path
  of every program at risk in the first slice.
- **Stopping at stage 2**: leaves server-style code (`await` in a handler a pipeline calls)
  blocking. The ADR-17790 decision already chose to go further.

## 4. Decision (maintainer, 2026-12-02, on #19831)

1. **Stage 2 takes (A)**: an `await` parks through the existing resume records, made exact
   for `await`. It covers a statement-level `await` in `for` and `try`, gated by the barrier
   count. The records fix also fixes #19830. (B), in-frame loops for every frame, is
   reconsidered only together with stage 3.
2. **Stage 3 is approved as §3 describes**: trampolined Raku calls, first inside task roots.
   ADR-0100 is amended: a trampolined call uses no native stack, and the frame chain's
   frame-count cap raises the same catchable "Too deep recursion (out of stack space)".
3. **Order of the entry points**: closures first, then named subs, then methods.

## 5. Amendment (2026-12-02, Accepted by the maintainer the same day): stage 3 parks by frame-chain replay

### 5.1 Why §3 is replaced

Starting stage 3 with closures showed what the enter/exit split of §3 costs.
`call_compiled_closure_in_unit` keeps four RAII guards across its body loop: `PragmaGuard`,
`MarkContextGuard`, `StateScopeGuard` and `CurrentPackageGuard`. It also keeps about fifteen
locals there. The guards hold `&mut Interpreter`, so they cannot live in a heap frame record.
Turning them into explicit restore records gives up the panic-unwind safety they exist for
(`todo/deep/panic-unwind-leaks-side-channel-call-state.md`), unless the trampoline grows its own
panic recovery. Repeated over the ten entry points, on the hottest path, that is weeks of work
for a goal a much smaller design reaches.

### 5.2 Decision

**An `await` in a routine a task root calls parks by replaying the chain of frames that
leads to it.**

1. **The callee parks as the root does.** When a parkable `await` runs in a frame the task root
   called, that frame parks exactly as stages 1 and 2 park the root: it saves its ip, locals,
   operand stack, env and loop/`try` records, then unwinds through its ordinary epilogue.
2. **Each caller parks at its call op.** A call op in a parkable frame is armed like an `await`
   site, with an operand-stack snapshot that includes the arguments. When the park signal
   comes back out of the call, the caller saves its own frame at that call op. This repeats up
   to the task root, so the parked task holds a chain of saved frames, outermost first.
3. **Resume replays the chain.** The root frame is rebuilt and re-runs its call op with the
   saved arguments. The callee's prologue runs again (binding the same arguments), then the
   callee claims the next saved frame of the chain instead of starting fresh, and so on down to
   the frame that parked. That frame re-runs its `await` on a promise that is resolved now.
4. **Order of the entry points**: closures (the `call_compiled_closure_in_unit` body loop),
   then named subs, then methods. Each needs only the claim/restore/JIT-skip hook stage 1 gave
   the closure root loop, plus a call-site arm. A call path without the hook is a barrier: the
   `await` below it blocks, as before.

### 5.3 Replay safety, a static check

A frame may be part of a replayed chain only if re-running its prologue is unobservable. A
callee qualifies when all of the following hold. Each is decided from the callee's code and
signature once per code object, like `body_can_park`.

- its body passes `body_can_park`: no `let`/`temp`, readonly marks, phasers or call
  temporaries;
- it has no `ENTER` and no `FIRST` phaser (a re-run prologue would run them again);
- no parameter has a default-value expression that contains a call;
- no parameter has a `where` clause that contains a call.

The re-run binding then computes the same bindings from the same arguments, with no side
effect. A frame that does not qualify is a barrier: an `await` under it blocks.

### 5.4 Consequences

- **No new mechanism.** Stages 1 and 2 already have the frame save and restore, the resume
  records and the barrier count; stage 3 adds the call-site arm and the chain.
- **No `unsafe`, no second call path, panic safety unchanged.**
- **Resume cost.** A resume replays O(depth) prologues, each O(arguments).
- **Recursion stays native.** ADR-0100's heap-bounded-recursion amendment (§3.1 item 4) is
  deferred. The trampoline of §3 remains the documented option for making Raku recursion
  heap-bounded, taken up only on its own decision.

### 5.5 Implementation notes (stage 3b, 2026-12-02)

Stages 3a (closures) and 3b (named subs) settled four points the amendment left open:

- **Which callee may claim an arm.** A call op arms for one kind of callee: a closure call op
  for a closure, a routine call op for a compiled routine. Any frame entered below the site
  takes the arm, so only the first callee entered can join the chain. A block that a builtin
  runs on the call's behalf (`map`'s block, a candidate's `where` block) never joins.
- **Light call paths.** A routine's light call paths push no call frame of their own. While a
  chain is active, a routine that does not join goes on the chain as a barrier, so its frame
  cannot be mistaken for a parkable frame with the same code.
- **Only frames that can reach an `await` join.** A callee joins only if its body awaits or
  calls a closure or a non-builtin routine (`body_can_park`), and the chain holds at most 256
  frames. Parkable frames run interpreted, so without these limits a deep recursion inside a
  `start` body lost the JIT's stack depth (ADR-17392).
- **The trade-off.** A routine that joins runs interpreted, even when what it calls can never
  reach an `await`. For example, a `start` body calls `work`, whose hot loop only calls
  `inc($x) { $x + 1 }`: `work` loses the JIT, at +35% instructions (617M → 836M Ir for 200k
  iterations). Stage 3b ships with this trade-off (decided 2026-12-02). The refinement is a static
  reachability check that resolves a callee's routine calls and recurses, memoized per code
  object. It is filed as #19922 and is due with stage 3c (methods), which widens the
  exposure.
- **Reachability (#19922, 2026-12-02).** The refinement landed as
  `Interpreter::code_reaches_await` (`runtime/task_park_reach.rs`). A frame reaches an `await`
  if it awaits or calls a closure, or if a routine it calls by name reaches one. The name
  resolves the way `resolve_function` sees it; every candidate of a multi counts; frame-lexical
  routines and names with no compiled body count as reaching. The walk is cut off at depth 64,
  and each result is memoized per code object once final: a "no" found inside a cycle is
  settled at the cycle's entry. It gates both the task root and every callee. The example above
  is back at 618M Ir. A wrong answer only trades speed: a frame that joins needlessly runs
  interpreted, and an `await` under a frame that should have joined blocks its thread, as it
  did before ADR-17790.
- **Methods (stage 3c, 2026-12-02).** Static-name method call ops (`CallMethod`,
  `CallMethodMut`) arm as method calls (`CallKind::Method`). The general method frame and the
  body run shared by the fast, lean and slot frames join the chain under the same rules as a
  routine. A frame is keyed by the method's own code, because a slot frame runs a copy of it. A
  method call reaches an `await` when some user method of that name, on any class, does; a
  builtin method name has none. Dynamic method calls stay barriers. Every entry point §5.2
  names is now covered.
- **A lazy `gather` uses the same chain (#23779, 2026-12-25).** A pull that meets a `take` in a
  routine the body called used to run that routine to its end. For the length of a pull the
  interpreter's `TaskPark` is now one of the pull's own (`TaskPark::gather`), whose root is the
  gather body (`vm/vm_gather_chain.rs`). A callee joins by the rules above, with "reaches a
  `take`" in place of "reaches an `await`" (`Goal::Take`). A `take` in a joined frame raises the
  usual take-limit signal; at the frame's exit `frame_parks` saves the frame and turns the signal
  into the park signal. `GatherCoroutineState::parked_calls` holds the frames between pulls.
  - The body joins only if it calls something that can take, so other gathers keep the JIT.
  - The chain holds at most 4096 frames, because tree walkers recurse.
  - A parameter default may compute a value here, but not have a side effect: the call is
    replayed at every pull. A callee with such a default still runs to its end, and so does one
    called in a condition, or in a loop that collects its iterations' values.
  - A region that declares a `sub` keeps its routine tables with the suspended frame
    (`vm/vm_region_registry.rs`), since a replayed declaration would capture other variables.
    This holds for a parked `await` as well.
- **More constructs resume a parked call (#23847, 2026-12-25).** `while`, `until`, `loop`,
  `repeat`, `given`, `when`, `default`, a bare block, a branch and a loop body with phasers hold
  resume records for a `take` already; they now accept a parked call as well
  (`vm_try_catch_gather::is_suspension`), so an `await` below them parks instead of blocking its
  thread.
