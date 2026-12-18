# ADR-22710: A BUILD/TWEAK phase step that only computes attributes runs as a method kernel with buffered stores

- **Status**: Accepted (2026-12-19, user)
- Date: 2026-12-18
- Issue: [#22710](https://github.com/tokuhirom/mutsu/issues/22710), part of
  [#18267](https://github.com/tokuhirom/mutsu/issues/18267) (method-call frame floor)
- Extends: [ADR-19537](19537-jit-specialized-method-calls-and-construction.md) D3 (method kernels:
  a leaf body evaluated without a frame, bail = rerun on the frame from unchanged state)
- Related: [ADR-22636](22636-direct-method-frame.md) (direct frame; its stop rule fired for Grid),
  `vm_phase_step_lean` (#19399, phase steps on the lean frame)

## Decision question

Should a construction phase step (`submethod BUILD`/`TWEAK`) whose body only reads the new
object's scalar attributes, calls their generated accessors, does kernel arithmetic and comparisons,
calls `max`/`min` on two kernel numbers and **stores scalar attributes** run as a method kernel?
The kernel would have no frame. Its stores would be buffered and committed only after the whole
body has run and every stored value has passed its attribute's type check.

## 1. Context

### 1.1 The workload

Graph's `LeftistHeap` (Anton's Grid-graph, ~81% of that benchmark) builds a `HeapNode` for every
merge step:

```raku
class HeapNode {
    has Mu $.value is required;
    has HeapNode $.left;  has HeapNode $.right;
    has Int $.rank;  has Int $.elems;  has Int $.depth;
    submethod TWEAK() {
        $!rank  = 1 + ($!right ?? $!right.rank !! 0);
        $!elems = 1 + ($!left ?? $!left.elems !! 0) + ($!right ?? $!right.elems !! 0);
        $!depth = 1 + max($!left ?? $!left.depth !! 0, $!right ?? $!right.depth !! 0);
    }
}
```

The step's bytecode is 47 ops:
- attribute reads: `GetLocal` of `!right`/`!left`;
- `JumpIfFalse`;
- `CallMethodMut { arity: 0, target_slot: Some(attr) }` for each accessor;
- `Add`, `ContainerizePair`;
- `CallFunc max/2`;
- `CheckReadOnly` + `SetLocal` of an attribute slot, three times.

### 1.2 What it costs

Profiling build, main + PR 22707, `tmp/hn.raku` slope (Ir per construction):

| shape | Ir |
| --- | --- |
| `HeapNode.new(:value, :left, :right)` | 69.1k |
| of which the TWEAK step (`run_construction_phase_steps` → lean frame) | 51k |
| — lean frame entry/exit | ~6k |
| — five `$!attr.accessor` calls through `exec_call_method_mut_site` | ~3.5k each |
| — three attribute stores through `step_run` | ~1.5k each |

Grid-graph 40×40 makes 12.5k such constructions. That is 0.58 G of its 3.97 G Ir (~15%).

The direct frame (ADR-22636) was the general answer to frame cost, and its stop rule fired on Grid
(−0.1%). Lean-frame trimming (PRs 22694/22698) gets a few hundred Ir per call. The body's own
operations are the cost here, and a method kernel already evaluates exactly these operations
(attribute reads, generated-accessor reads, `+`, truth tests) in tens of Ir each. The kernel lacks
only stores, `max`/`min`, and an entry from the construction phase.

## 2. Decision

### D1. Phase-step kernels are compiled once per construction plan

`build_construction_phase_steps` already pins the step's `def` and decides its lean plan
(`phase_step_lean_plan`). Next to it, it compiles a `MethodKernel` for the step when all of these
hold:
- the step is a class step (not a role step);
- `phase_step_lean_plan` admitted it;
- the signature is the implicit invocant plus `*%_` and nothing else;
- the body compiles under the kernel's closed op list (ADR-19537 D3) plus D2.

Anything else keeps today's path unchanged.

### D2. Three op additions, admitted only for a phase-step kernel

1. **`AttrAccessor(slot, name, memo)`** handles `GetLocal(attr slot)` immediately followed by a
   zero-argument `CallMethodMut` whose `target_slot` is that slot. It reads the attribute (as
   `KOp::Attr`), then answers through `kernel_accessor_read` as `ParamAccessor` does. That means a
   generated accessor the accessor lane holds for the value's layout, and a bail otherwise.
2. **`MaxMin(is_max)`** handles `CallFunc max|min` with arity 2 and no arg sources, over two kernel
   numbers. It is admitted only when the name resolves to the core sub at the call, using the guard
   the interpreter's own builtin `CallFunc` fast path uses (no lexical or user `&max`, no wrap). If
   that guard fails per call, the kernel bails. `ContainerizePair` before such a call is a no-op on
   a kernel number and is skipped.
3. **`AttrStore(slot)`** handles `CheckReadOnly(_)` followed by `SetLocal(attr slot)`. It pops the
   value and appends `(slot, value)` to the kernel's **store buffer**. The value itself stays on the
   stack where the frame's `SetLocal` leaves it. Nothing is written yet.

The compiler refuses:
- a read of an attribute slot after a store to that slot (no buffer lookups needed);
- a second store to the same slot;
- `GetLocal` of `%_` or of any non-attribute local.

### D3. Commit after the body, all or nothing

When the body ends, the kernel checks every buffered `(slot, value)` against the attribute's
declared constraint:
- an untyped, `Mu` or `Any` attribute takes any kernel value;
- `Int` takes `KV::I`;
- `Num` takes `KV::F`;
- `Str` takes `KV::S`;
- `Bool` takes `KV::B`;
- any other constraint, a native attribute or a `where` clause makes the step's kernel refuse at
  compile time.

Only if every check passes does it write each value into its attribute container through the same
attribute-site cache `kernel_attr_read` reads through (layout id pinned, `has_undeclared` false). A
cold site or a changed layout bails before the first write.

So a bail at any point leaves the object exactly as it was. The step then reruns on the lean frame
from the start (ADR-19537 D3's invariant, unchanged).

### D4. The per-call gates are the method kernel's, plus the phase step's own

A phase-step kernel runs only when every one of these holds:
- `kernels_enabled()`;
- no user infix operator;
- no wrap chain (`has_any_wrap_chains`, already asked for the pinned run);
- the bail streak is below `MAX_BAIL_STREAK`;
- `phase_step_lean_args_ok` (the same per-construction argument check the lean frame asks, shared
  across steps).

A step that bails `MAX_BAIL_STREAK` times in a row disables its kernel, as method kernels do.

### D5. Nothing a frame would expose is lost

The step runs no user code: generated accessors only, the core `max`/`min`, and built-in
operators. It cannot throw, because anything that would throw bails instead. Nothing can therefore
observe the missing frame: no `callframe`, `CALLER::`, backtrace, `samewith` or `nextsame`. The
object is still under construction and unpublished. The step's return value is ignored by the
construction, and a kernel value is never a `Failure`, so the submethod's unhandled-failure check
has nothing to see.

### D6. Switch

`MUTSU_PHASE_KERNEL=off` makes `build_construction_phase_steps` skip D1 (read once per process),
for A/B and as a fallback. The global kernel switch (JIT off, profiler) also covers it.

## 3. Invalidation

- **Class or role redefinition, `augment`, `^add_method`:** these move the registry generation and
  retire the construction plan that owns the kernel. The next construction compiles a new plan.
- **Accessors replaced by a user method (`method rank { ... }` in a subclass or by augment):** the
  accessor lane holds no generated read for that layout, so `AttrAccessor` bails per call.
- **Attribute layout change (a mixin on the object, an undeclared attribute):** the attribute-site
  layout id check fails, and the step bails before any store.
- **A lexical `&max`, or one imported into the class body's scope:** the compile-time admission
  refuses `MaxMin`, and the per-call builtin guard catches a later rebinding.
- **`wrap` of anything, user infix operators:** covered by the per-call gates (D4).

## 4. Cost when the kernel misses

Per call, a bail costs:
- the kernel ops that ran (tens of Ir each), plus the gate checks (~100 Ir);
- then exactly today's lean-frame run.

After 8 consecutive bails the kernel stops being tried and the cost returns to today's. No path
gets slower than that bound, and no new fallback is added: a bail goes to the existing lean frame,
not to a slower one.

## 5. Targets

| shape | today | target |
| --- | --- | --- |
| HeapNode TWEAK step | 51k Ir | ≤ 5k Ir |
| `HeapNode.new(:value, :left, :right)` | 69.1k Ir | ≤ 25k Ir |
| Grid-graph 40×40 total | 3.97 G Ir | ≤ 3.5 G Ir (−12%) |

If the Grid total gains less than 5% after S2, stop and record why, as ADR-22636's stop rule did.

## 6. Stages

- **S1:** the kernel object-truth answers (PR for #18267, already gated). `$!right ?? …` on an
  instance needs them.
- **S2:** D1–D4 with `AttrAccessor`, `AttrStore` and the commit, plus tests. The tests cover a
  typed attribute store, a type-check failure (it bails and the frame reports it), a subclass
  accessor override, a mixin, a wrap, a lexical `max`, a store-then-read refusal, and a bail
  mid-body leaving no partial store.
- **S3:** `MaxMin`, then measure Grid and Trie-creation.

## 7. Risks

- **Compile-time admission bugs:** a store kernel is the first kernel that writes. The
  all-or-nothing commit and the read-after-store refusal keep the old invariant. The tests in S2
  hit each refusal.
- **Debug-build cross-check:** under `debug_assertions`, the committed attribute values are compared
  with a lean-frame rerun on a clone of the object, so a divergence fails tests rather than
  silently differing.

## 8. Alternatives

- **Inline accessors and stores in the lean frame's JIT:** this keeps the ~6k frame, and each op
  still goes through the interpreter's site protocol. It is a smaller gain for more JIT surface.
- **Teach the slot/direct frame to take phase steps:** ADR-22636's measurements show the frame
  itself is no longer the dominant part. The body's ops are.
- **A rewrite rule special-casing `max`:** too narrow. D2's `MaxMin` is the general form of the
  same thing.
