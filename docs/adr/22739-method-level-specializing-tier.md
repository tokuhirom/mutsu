# ADR-22739: Hot routine bodies compile to type-specialized native code, with guards and deoptimization

- **Status**: Accepted (tokuhirom, 2026-12-19)
- Date: 2026-12-19
- Issue: [#22739](https://github.com/tokuhirom/mutsu/issues/22739), for
  [#21074](https://github.com/tokuhirom/mutsu/issues/21074) (Anton's application benchmarks)
- Starts: [ADR-19315](19315-speculative-optimization-with-deopt.md)'s "Phase 2". That ADR said
  to build it "only when a measured workload requires it", and named the workload: "long-running
  dynamically typed code where rakudo's spesh, not rakupp, is the reference that mutsu loses
  to". §1 shows that workload. Its §3 cost, risk and test estimate is the starting point here.
- Builds on: [ADR-19540](19540-deoptimization-is-not-ruled-out.md) (deopt is allowed),
  [ADR-0004](0004-jit-strategy.md) (Cranelift, safepoint polling),
  [ADR-19537](19537-jit-specialized-method-calls-and-construction.md) (call-boundary guards,
  the spec gate epoch D2a, guard-stress mode).
- Related: [ADR-22636](22636-direct-method-frame.md) / #18267 (the frame floor),
  [ADR-22733](22733-frameless-inline-leaf-methods.md) (frameless leaf inlining in the
  interpreter), [ADR-22730](22730-code-layout-for-module-style-workloads.md) (code layout),
  [ADR-19288](19288-native-int-num-kernels.md) and its kernel family (closed op lists that rerun
  from the start).

## Decision question

mutsu runs almost every method body in the bytecode interpreter, over boxed values, and charges
every op for checks whose answers do not change from call to call. rakudo observes the types at
each site, compiles the routine for them, and falls back to the interpreter when an assumption
breaks. Should mutsu add the same kind of tier: per-site type feedback, whole routine bodies
compiled to native code for the observed types, guards with frame-state maps, and
deoptimization into the interpreter at the failing guard?

## 1. Context

### 1.1 Where mutsu loses

PGO build of main 79bde40f (the build that ships), 4-core container, second run, seconds:

| script | mutsu | rakudo 2026.11 | rakupp 5.12 | mutsu / rakudo |
|---|---:|---:|---:|---:|
| Trie-creation | 43.3 | 17.6 | 29.3 | 2.5x |
| Grid-graph | 13.2 | 7.8 | 6.9 | 1.7x |
| 1D-integrals | 9.2 | 5.3 | 2.7 | 1.7x |
| Find-clusters (seeded) | 9.9 | 6.8 | 5.7 | 1.5x |
| Trie-native | 4.3 | 2.1 | 1.8 | 2.0x |
| File-imports | 1.23 | 0.98 | 0.73 | 1.3x |

mutsu beats rakudo on the other 8 Anton scripts and on all 22 rakupp-suite kernels. The rows
above are the long-running, object-heavy, dynamically typed ones.

### 1.2 What the time is spent on

**Bodies, not frames.** The #18267 work cut the method frame for months (ADR-22636, ADR-22710,
PRs 22634-22729: Grid 6.39G → 3.31G Ir on its reduced fixture). Its last profile puts the whole
lean-frame overhead at ~10% of Grid. The rest is body interpretation.

**The bodies are interpreted.** `MUTSU_VM_STATS` on three 20x20 Grid searches:

- 94k method dispatches, 28k JIT entries, 797k interpreted opcodes;
- the top opcodes are `GetLocal` 256k, `ContainerizePair` 84k, `CallMethodMut` 77k,
  `LoadConst` 41k, `SetLocal` 37k, `MarkRwArgRefContextCallee` 32k, `JumpIfFalse` 31k,
  `SetVarDynamic` 28k, `Not` 23k, `DerefContainer` 18k, `CheckReadOnly` 16k,
  `MarkArrayShareSource` 11k.

About a third of those ops are bookkeeping that exists because the interpreter cannot know, at
the op, what the caller passed or whether a container escapes: readonly marks, rw-context marks,
share-source marks, containerizing a Pair for a named argument the callee takes apart again.

**Per-op cost is generic.** On the 1D-integrals trapezoidal part (13.4G Ir, PGO), the self cost
splits as: value tag decode, refcount and drop 24%; call, dispatch and bind 17%; name and `Env`
lookup 9.5%; hash 6.7%; malloc 5.4%; the op loop itself 5%. Each op decodes the NaN-box of each
operand, even when the same op saw the same kinds on every one of its million executions.

**Per instruction it is slow too.** mutsu runs 1.5x rakupp's instructions on that part but
takes 3.3x its time. 90% of the Ir runs through 9,586 cache lines of machine code (rakupp:
2,860) and 5,577 functions (rakupp: 212). The interpreter's tiers (op loop, site lanes, plan
replay, lean frame, kernels, spec arms) each have their own code, and a hot method touches most
of them. ADR-22730 attacks the layout; it cannot shrink the number of layers.

**What it is not.** Removing every atomic refcount instruction (68k `lock` prefixes patched out
of the PGO binary) changes 1D by 0%, Frequent-sets by 0%, Trie-small by ~3% and Grid by ~7%.
Non-atomic refcounting alone does not close these rows; ADR-0001 layer 3c stays frozen (user
decision 2026-12-19).

### 1.3 What rakudo does on the same scripts

MoarVM's profiler, same scripts, routine entries:

| script | user-code entries | inlined | setting entries | inlined |
|---|---:|---:|---:|---:|
| Trie-small | 1.73M | 82% | 12.6M | 62% |
| Grid | 11.0M | 64% | 55.6M | 56% |
| 1D-integrals | 1.04M | 33% | 24.9M | 52% |
| Find-clusters (seeded) | 3.14M | 33% | 73.8M | 55% |
| Quantile | 1.60M | 23% | 43.0M | 51% |

Over 99% of the remaining entries run JIT-compiled specializations. Inlining is half the story;
the other half is that every non-inlined routine runs a body specialized for the types it saw:
guards at entry, resolved method lookups, attribute reads at fixed offsets, unboxed
arithmetic where the facts allow it.

### 1.4 What mutsu already has, and why it does not reach these rows

| tier | what it compiles | why it misses these bodies |
|---|---|---|
| JIT (ADR-0004) | a routine, op by op, as calls to the same Rust helpers | no type facts: each helper decodes and checks as the interpreter does; bails on many ops |
| kernels (ADR-19288, 22416, 22521, 22539, 22710) | closed op lists, rerun from the start on a bail | a body with a call, a `my`, a loop over a user iterator or a named argument does not fit a closed list |
| spec arms (ADR-19537 S1-S3) | the call boundary: accessor reads, direct calls | the callee body still runs generically |
| lean/direct frame (ADR-22636) | a cheaper frame | the body still runs generically |
| inline leaves (ADR-22733, Proposed) | leaf bodies, no frame | leaves only: Grid's `merge-nodes`, `insert`, Trie's `merge` are not leaves |

Each tier was sized to need no deoptimization: it either guards before any effect or reruns a
region with no effect. That rule is what keeps them out of real method bodies, which have
effects (stores, calls) between the points where an assumption can break.

## 2. Decision

Build a third execution tier for hot routines: **type feedback in the interpreter, a
specializing compiler from bytecode to Cranelift IR, and deoptimization back into the
interpreter**. The interpreter stays the baseline and the only tier for cold code.

### D1. The unit: one routine body, specialized for an entry type tuple

- A *specialization* is one compiled body of one `CompiledCode` (method, sub, pointy block or
  closure), for one *entry tuple*: the invocant's class, each positional argument's kind
  (Int, Num, Str, Bool, an instance of class C, Array, Hash, other), and the set of named
  arguments present.
- A routine keeps at most 4 specializations. A fifth tuple runs the interpreter.
- Entry is from the call plan (D6). The entry check compares the tuple; a mismatch is not a
  deopt, it is a different specialization or the interpreter.

### D2. Type feedback

- Each `CompiledCode` gets an entry counter; each feedback-bearing op gets a slot in a
  side table indexed by ip: receiver class at `CallMethod*`, operand kinds at arithmetic and
  comparison ops, result kind of a call, element kind read from an `Array`/`Hash`.
- Slots record up to 2 kinds, then "megamorphic". Recording starts after 50 entries and the
  routine is compiled after 1,000 entries or 10,000 loop back-edges (OSR is out of scope, D8).
- Feedback is written by the owning thread only; a routine shared across threads records from
  whichever thread compiles it (ADR-12814: the side table is per interpreter, the compiled code
  is shared and immutable).

### D3. The compiler

- Input: the bytecode and the feedback. Output: Cranelift IR with SSA values carried as
  unboxed `i64`, `f64`, `bool`, `Gc` pointer of a known class, or a generic NaN-boxed word.
- A fact from feedback is turned into a **guard** at the op that needs it. After the guard the
  value is typed, and the following ops in the body use the typed form: an attribute read is a
  load at the class's slot offset, an `Int` add is an `iadd` with an overflow check, a method
  call on a known class is a direct call to that method's specialization (or its plan entry).
- Bookkeeping ops are removed when their answer is known at compile time: readonly marks on
  parameters that are never written, rw-context marks when the callee's parameters are not
  `is rw`, `ContainerizePair` for named arguments passed to a specialization that takes them as
  values, `CheckReadOnly` on a local that is never bound to a readonly container.
- Locals live in SSA values; `Env` is materialized only on deopt or when the body has an op
  that needs it (`EVAL`, `CALLER::`, symbolic lookup), which makes the body ineligible in
  stage S2 and a deopt point from S3.
- Ops the compiler does not specialize are lowered to the same helper the JIT calls today, with
  the operands boxed. Coverage grows by ops, not by whole bodies.

### D4. Deoptimization

- Every guard and every call site has a **frame-state map**: for each live local and value
  stack slot, where its value is (an SSA value with its unboxed kind, or a constant) and how to
  box it.
- On a failing guard, the compiled code boxes the live values, builds one interpreter frame
  (locals, value stack, ip of the guarded op), and resumes the interpreter there
  (`run_range_from` at an arbitrary ip). The op that failed its guard runs again in the
  interpreter with the generic path.
- A call made from compiled code returns into compiled code. If the callee changed a fact that
  compiled code relied on (D5), the return checks the epoch and deopts at the return point.
- Stage S4 adds inlined frames: a map then rebuilds a chain of frames, outermost first, so
  that `callframe`, backtraces, `CALLER::` and `&?ROUTINE` see the frames the interpreter would
  have. Until S4, only leaves are inlined, and a leaf has no observable frame (ADR-19537 D3).
- A routine that deopts more than 8 times in a row from the same guard is recompiled without
  that fact; one that is recompiled 3 times runs in the interpreter for the rest of the
  process.

### D5. Invalidation

- Facts about the program (a method table, a class's attribute layout, a sub's definition, a
  multi's candidate list, `wrap`, `augment`, MOP changes, `EVAL`, a module load) are checked
  against the spec gate epoch of ADR-19537 D2a, and per class against the class's method-table
  epoch.
- Compiled code reads the epoch at entry and after each call that can run arbitrary code. A
  changed epoch deopts at that point. Code is never patched; stale code fails its checks and
  is dropped when its routine's specializations are rebuilt.
- Another thread running stale code sees the changed epoch at its next call return or
  safepoint poll and deopts there. No cross-thread patching.

### D6. One call protocol

The call site's plan (ADR-18580, ADR-19537) gets one more answer: "enter specialization N of
routine R". Every caller tier (interpreter op, spec arm, JIT helper, compiled code) enters
through the same plan, so a specialization is reached from every caller once it exists. This
is the "one call protocol" of the proposal, and it is introduced as part of S2, not as a
separate campaign.

### D7. Testing

From ADR-19315 §3, unchanged:

- `MUTSU_SPEC_STRESS=1`: every guard fails on its first check and every specialization deopts
  at every guard once. Runs `t/` and the whitelisted roast in CI.
- `MUTSU_SPEC_EAGER=1` (added 2026-12-31): a routine is compiled from its second call on and lowered
  to native code after three runs, a loop is hot after one iteration. The stress mode does not lower
  these thresholds, stops a body right after its first effect and turns native code off, so it runs
  neither a whole body nor an inlined one; this mode runs both under tests that call a routine a few
  times.
- Three-way differential runs of the `t/` fixtures: interpreter only, current tiers, the new
  tier. Byte-identical output.
- An invalidation matrix test: each source in D5 applied mid-loop to a hot specialized call,
  single- and multi-threaded.
- A debug-build frame-state verifier: at each deopt, also run the region from the routine's
  entry in the interpreter and compare the frames.
- `MUTSU_SPEC_TIER=off` turns the tier off. Each stage lands with ecosystem ledger parity.

### D8. Out of scope

- On-stack replacement into a running loop (a long-running mainline loop still runs in the
  interpreter or a kernel). A later ADR decides it from a measured row.
- Escape analysis beyond what kernels already do (ADR-22416).
- Retiring existing tiers. Each retirement is decided after S4, by measurement, under
  ADR-22730's footprint ratchet.

## 3. Stages and exit targets

Each stage is measured per the `perf-tuning` skill (paired, warm, profiling build for Ir, PGO
build for wall time) and lands only when it meets its exit target. A stage that cannot meet its
target stops the campaign for re-planning, rather than slicing further.

| stage | content | exit target |
|---|---|---|
| S0 | Fixtures (`benchmarks/spec-tier/`: Grid's LeftistHeap methods, Trie's `merge`, NIntegrate's trapezoid step, each as a 1-2 s loop), `MUTSU_VM_STATS` counters (entries, specializations, guards, deopts by reason), `MUTSU_SPEC_TIER=off` | none (measurement) |
| S1 | Feedback slots and counters (D2), no compilation | ≤ 1% Ir overhead on the fixtures and on `benchmarks/` |
| S2 | Compiler for bodies with no deopt point after an effect: guards only at entry and before the first effect, bails rerun the call. One call protocol (D6) | the fixtures' leaf and straight-line methods ≤ 1/3 of today's Ir per call |
| S3 | Frame-state maps and single-frame deopt (D4), epoch checks after calls (D5). Bodies with calls, loops and stores | Grid-graph ≤ 1.2x rakudo wall (from 1.7x); the trapezoid fixture ≤ 1/2 of today's Ir |
| S4 | Inlining with multi-frame reconstruction | Trie-creation ≤ 1.2x rakudo wall (from 2.5x); Grid ≤ 1.0x |
| S5 | Close: all six rows in §1.1 at ≤ 1.0x rakudo wall, then a separate measurement of which older tiers the new one makes redundant | the rows in §1.1 |

The close target is rakudo, not rakupp: rakupp's lead on these rows comes from a C++ runtime
and escape analysis; the tier is the structural prerequisite for the later work toward rakupp,
not the whole of it.

## 4. Consequences

- The largest single change to the execution model since the bytecode VM. ADR-19315 §3
  estimated 10-20k lines; this ADR does not lower that estimate.
- Every new opcode needs either a specialization rule or an explicit "lower to the helper"
  entry, plus a frame-state description. CI enforces it the way `frame_needs_v2`
  (ADR-22636) enforces exhaustive op classification.
- ADR-22733's leaf inlining and ADR-19537's stage S4 become unnecessary once S4 here lands for
  JIT-reachable code. They are still worth landing first: they cost weeks, pay now, and their
  admission rules (what a leaf is) are reused by this tier's inliner.
- #18267's frame work stays useful: cold routines and anything this tier declines still take
  the interpreter's frame.

## 5. Alternatives considered

- **Keep cutting the interpreter (#18267, ADR-22733, kernels).** This has been the strategy
  since ADR-19315. It brought Grid from 27.7 s to 13.2 s in two days, but the remaining cost is
  spread over bodies with no hot line, and each further cut is a few percent. It cannot remove
  per-op kind checks, because the interpreter does not know the kinds.
- **Grow the kernels' closed op lists until they cover method bodies.** A kernel reruns a
  region from its start. A method body with a store followed by a call cannot rerun, so this
  becomes deopt under another name, without the frame-state maps that make it correct.
- **Typed resolved IR (ADR-0110/0112).** TRIR types what the source declares. The Anton modules
  declare few types; their facts come only from observation.
- **Non-atomic refcounting (ADR-0001 layer 3c).** Measured at 0-7% (§1.2). Not adopted.
- **A tracing JIT.** Records hot paths across calls. It needs the same deopt and frame-state
  machinery, and traces explode on the polymorphic, branchy method bodies of these modules.

## 6. Risks

From ADR-19315 §3, in its order: silent wrong answers after a deopt (a frame-state map that
omits or mis-boxes a live value), incomplete invalidation, thread interactions with the
cooperative STW, maintenance cost per opcode, and compile time (Cranelift is already 12% of
some short runs). D7's stress mode and verifier exist for the first; D5's epoch-only design
(no patching) narrows the second and third; D3's "lower to the helper" default bounds the
fourth; D2's thresholds bound the fifth.

## 7. Open questions

- The thresholds in D2 and D4 (50 / 1,000 / 8 / 3) are first guesses and are fixed at S1 from
  the counters.
- Whether specializations are cached across runs with the precompilation cache. Not in these
  stages: feedback is per run.
- Whether S3 deopts mid-loop or only at loop heads. S3 decides from the fixture profiles.
