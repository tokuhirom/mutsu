# ADR-22416: Loop kernels scalar-replace non-escaping objects and inline leaf method calls

- **Status**: Accepted (maintainer decision 2026-12-16)
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22416](https://github.com/tokuhirom/mutsu/issues/22416)
- **Related**:
  - [ADR-19288](19288-native-int-num-kernels.md): native kernels, the closed op list (D1), entry
    guards (D2), bail and rerun (D4) and loop kernels (D5). This ADR extends the loop kernel.
  - [ADR-19537](19537-jit-specialized-method-calls-and-construction.md): specialized calls and
    construction behind call-boundary guards. Its S4 stage (leaf inlining at the call site) is
    folded into this ADR, for loops (§D4). Its D2b amendment ("no loop-level guard hoisting
    yet") is relaxed for loop kernels only (§D5).
  - [ADR-19399](19399-construction-kernel.md): the construction kernel, whose direct-slot form
    (`CtorKernel::direct_slots`) gives the attribute lanes (§D2).
  - [ADR-19540](19540-deoptimization-is-not-ruled-out.md): deopt is permitted. This design does
    not need it (§4).
  - [ADR-12814](12814-concurrency-memory-safety-follows-rakudo.md): concurrency (§D6).

## 1. Context

### 1.1 The gap

rakupp went from 5.9.0 to 5.12.0 on the bench rows on 2026-12-13. Its `method-call` row fell
from 0.153 s to 0.010 s, and the timed section from 0.046 s to 0.0002 s. mutsu stayed flat, so
`method-call@section+jit` now trails rakupp by about 23x. The benchmark's loop is:

```raku
my $p1 = Point.new(x => 0, y => 0);
my $sum = 0e0;
for ^10000 {
    my $p2 = Point.new(x => $_, y => $_ * 2);
    $sum += $p1.distance-to($p2);   # (($!x - $other.x) ** 2 + ($!y - $other.y) ** 2).sqrt
}
```

Per iteration on this box (warm wall time; mutsu is a profiling build):

| loop body | rakupp 5.12 | mutsu |
|---|---:|---:|
| `Point.new` only (the object does not escape) | 12 ns | 406 ns |
| the method call only | 14 ns | 181 ns |
| accessor reads, `**` and `.sqrt` only | 14 ns | 211 ns |
| the object pushed to `@keep` (escapes) | 407 ns | 1,265 ns |
| a polymorphic receiver | 1,523 ns | 932 ns |

So rakupp's 5.12 gain is allocation elision plus inlining. Where the object escapes or the
receiver is polymorphic, the gap is 3x or mutsu is ahead.

### 1.2 Where mutsu's iteration goes

About 6,600 Ir per iteration after PR #22415 (callgrind slope, N=2000 vs 10000):

| part | Ir |
|---|---:|
| `$p1.distance-to($p2)` through the borrowed direct arm | ~2,000, of which the numeric method kernel ~1,070 |
| `Point.new(x => $_, y => $_ * 2)` (site memo, direct-slot kernel, one instance) | ~2,050 |
| `my $p2` (`SetVarDynamic` + `SetLocalDecl`) | ~1,330 |
| `Point` (`GetBareWord` memo hit) | ~410 |
| loop driver, `$sum +=` store | the rest |

The profile is flat: dozens of 30-90 Ir pieces (guards, `KV::of`, `view_kind`, drops, the
instance's allocation and its `DESTROY` bookkeeping). ADR-19537 S4 at the call site would remove
about 1,500 Ir, so the iteration would stay near 5k. No sum of such cuts reaches rakupp's ~40 Ir.

### 1.3 Why the loop kernel is the place

The loop kernel (ADR-19288 D5) already compiles a whole loop body to native code, entered once
per execution of the loop, with slots as machine values and per-iteration bail and rerun. It
declines this loop only because the body has object values and method calls, which are not on
its op list. Its admission is a closed op list over bytecode, which is exactly the shape a
conservative escape analysis needs: every use of a value is an op the list knows.

## 2. Decision

**A loop kernel admits object values of a known class in three forms, with a closed list of
uses for each. A body-local object whose every use is on the list is never allocated: its
attributes become native lanes.** Method calls on those values are inlined from the method
kernel's ops. Everything else still declines the loop.

### D1. Object kinds in the kernel's typing

The typing pass (`vm_loop_kernel_typing`) gains one slot and stack kind, `Obj(c)`, for a value
of class `c`, in one of three forms:

| form | what it is | where its attributes live |
|---|---|---|
| **virtual** | a body-local `my $v = C.new(k => e, …)` (D2) | one native lane per attribute, in registers |
| **carried** | a slot the loop reads but never writes, holding a plain instance at entry (`$p1`) | in the instance, read through a narrow helper per use |
| **type** | `C` itself, from a `GetBareWord` or a constant | nothing; it only feeds `.new` |

`c`, its layout id and each attribute's slot index and kind (`Int` or `Num`) are fixed at
kernel compile time.

### D2. Virtual objects: when a construction is scalar-replaced

`my $v = C.new(k1 => e1, …, kn => en)` in the loop body is virtual when all of these hold at
kernel compile time:

1. **The class.** The construction site memo (`CtorKvSiteMemo`, PR #22415) holds an entry for
   this site with a direct-slot kernel (`direct` is `Some`) and `lazy_ok` set. So no BUILD,
   TWEAK, custom `bless`, BUILD override, `is built(:bind)` or replaced BUILDPLAN runs; every
   argument is stored as it is into its slot.
2. **No DESTROY.** No class in `c`'s MRO declares `DESTROY`, so the number of instances is
   unobservable.
3. **The attributes.** Every attribute is a `$` attribute that is untyped or nominally `Int` or
   `Num`, is not `is rw`, has no default that runs code, and gets either an argument or no
   default at all. An attribute with no argument and no default is a lane holding the type
   object `Any`, which only an accessor read may observe (D3).
4. **The values.** Each `ei` types as `Int` or `Num` in the kernel. A typed attribute's kind
   must match, or the region declines.
5. **The slot.** `$v` is declared in the body (`SetVarDynamic { reset: Fresh }` +
   `SetLocalDecl`), has no type constraint, and is a lean slot: no env sync, no reflective
   capture, no closure captures it (`lean_readonly_term_slot`'s conditions, ADR-17376).
6. **Every use is on the closed list (D3).**

The construction compiles to lane assignments: no allocation, no Pairs, no call.

### D3. The closed list of uses

A `GetLocal` of a virtual slot is admitted only as the start of one of these patterns. Any other
read, or any other op that consumes the value, declines the whole region (the value escapes):

| use | lowering |
|---|---|
| `$v.a` where `a` resolves to the generated accessor of attribute `a` | the lane |
| receiver of an inlined method call (D4) | the lanes, as `self` |
| argument of an inlined method call (D4) whose kernel reads that parameter only through accessors (`ParamAccessor`) | the lanes |

So these all escape and decline: a store into another variable, an element or an attribute; a
`push`; `return`; passing to a sub or to a method that is not inlined; `===`, `.WHICH`, `.WHAT`,
smartmatch, stringification, `say`; a parameter use other than an accessor inside an inlined
kernel (`Param(i)` pushed as a value, `SelfValue`).

A carried object has a looser list. It is a real instance, so a read of its attributes through
the helper is always sound. It is admitted as a receiver or argument of an inlined method call
and as the receiver of an accessor read. Any other use declines, so the kernel never needs a
`Value` for it.

### D4. Inlined method calls

A `CallMethod`/`CallMethodMut` whose receiver types as `Obj(c)` is inlined when, at kernel
compile time:

- the site IC (ADR-19537 D5) has an entry for class `c` with a method kernel that runs on the
  numeric lane (`vm_method_kernel_num::numeric_ops`), and the entry passes the direct path's
  static admission (`direct_entry_ok`);
- each argument types as `Int`, `Num` or `Obj(c')`, and an `Obj` argument's class is the IC
  entry's argument key;
- every `ParamAccessor`/`SelfMethod` in the kernel resolves to a generated accessor of a known
  attribute slot for its class (the kernel's accessor memo, or the accessor lane);
- the kernel has no `SelfMethod` that is a real call (`kernel_self_call`).

The kernel's ops are lowered into the loop's CLIF: `Attr`/accessor reads become lane reads
(virtual) or helper reads (carried); `+ - *` use the loop kernel's own checked lowering; `** k`
with a constant `k` and `.sqrt` call the same routines the method kernel calls
(`num_pow_const`, `num_sqrt`). The result is an `Int` or `Num` stack value.

This is ADR-19537 S4 for the call sites a loop kernel admits. S4 for call sites outside loop
kernels is not pursued by this ADR.

### D5. Guards: once per kernel entry, re-checked at each poll

A loop kernel records, at compile time, what each inlined call and each virtual construction
relied on: the spec gate epoch, both registry generations, each class's construction plan
identity, the bareword answer for each `GetBareWord`, and the method-table generation of each
inlined entry. At entry, alongside ADR-19288 D2's guards, it checks:

1. the spec gate epoch and the registry write and method generations are the recorded ones;
2. each `GetBareWord` still gives the recorded type object (the bareword memo's hit test, run
   once);
3. each carried slot holds a plain instance of its class with the recorded layout and no
   undeclared attributes.

A failing guard runs the loop on the generic path. This is the loop-level guard hoisting that
ADR-19537 D2b deferred. It is sound here for ADR-19288 D2's reason: an admitted region runs no
code that can move a generation, rebind a name or change a class. The only other writer is
another thread (D6). For that, the guards are re-checked at the kernel's existing poll points
(ADR-19288 D4's countdown). A change makes the kernel bail at the start of the current
iteration, and the generic path continues from there.

### D6. Bail, exit and threads

- **Bail.** ADR-19288 D5's per-iteration rerun holds unchanged, and so does the invariant it
  rests on. A bail anywhere in an iteration is unobservable because an admitted loop region has
  only two kinds of effect:
  - **slot writes**, which live in the kernel's registers until exit; on a bail the kernel writes
    back the slots' values from the start of the iteration (ADR-19288 D5);
  - **element stores** into arrays and hashes (`vm_loop_kernel_emit_elem`), which are idempotent
    on replay: a store either writes or declines with no mutation, and the region never reads an
    array it stores into (`carried_slots` declines that), so the rerun rewrites the same elements
    with the same values.

  Everything else on the op list is pure: no I/O, no call into generic code (a `CallFunc` must
  reach a sub kernel, which is itself pure, ADR-19288 D1/D3), and no allocation the program can
  see. This ADR adds no effect to that list. A virtual construction is lane assignments; an
  inlined numeric kernel only reads (lanes or a carried instance's attributes through the lock)
  and computes. A carried attribute read is a read. So the iteration that bails has done nothing
  that the generic rerun would see twice. A virtual object is created in the iteration that uses
  it, so the rerun recreates it. The only extra step is the slot's own state at the iteration's
  start, which is the previous iteration's object; see the next item.
- **Exit and bail writeback.** A virtual slot is written back as a real instance, built from its
  lanes by the direct-slot kernel (`run_ctor_kernel_direct`). That is one allocation per kernel
  exit or bail, never per iteration. The frame afterwards is what the generic path would have
  left: the slot holds an instance of `c` with the last iteration's attribute values. Its
  identity differs from the instance the generic path would have built, but no one saw that
  instance (D3).
- **Threads.** A carried object's attributes are read through the same lock as today, per use,
  never hoisted. A writer on another thread is seen as the interpreter would see it. A method
  table change on another thread is seen at the next poll (D5). Before that, the loop behaves as
  if ordered before the change, which ADR-19537 D7 already accepts for a single call.

### D7. What is not in this decision

- Objects that escape. They stay real; ADR-19537 S5 and ADR-19510 make them cheaper.
- Inlining non-leaf methods, methods that call other methods, or `Str` kernels.
- Scalar replacement outside loop kernels (sub kernels, the bytecode JIT).
- Attributes of kinds other than `Int`/`Num` (`Str`, objects, aggregates). They can be added
  later as lane kinds; until then such a class is not virtual.

## 3. Cost and benefit

The gain is about 6,500 Ir per iteration of a loop that builds and consumes a small object
(`method-call`: ~6,600 to ≤ 100 Ir, roughly the 23x rakupp now has), and smaller gains for loops
that only call leaf methods or read accessors of carried objects (E1). The downside is the risk of
a silent miscompile: an escape or a source of change the closed lists miss would give a wrong
answer with no error. It is bounded by admitting only listed uses (an unlisted use declines),
reusing existing guards, and the E3 differential, stress and double-execution tests, but it is
the reason every stage lands separately behind `MUTSU_KERNEL=off`.

## 4. Deopt is not needed

| situation | handled by |
|---|---|
| a guard fails at entry | the generic loop runs; nothing ran natively |
| a guard fails at a poll | bail at the iteration start, which the rerun covers (ADR-19288 D5) |
| overflow, a zero divisor, a type mismatch in an inlined kernel | bail and rerun the iteration |
| the loop ends | write back, with virtual slots materialized once (D6) |

No frame is reconstructed mid-iteration, so no frame-state map is needed.

## 5. Stages

Each stage is its own PR, measured with callgrind per the `perf-tuning` skill, and lands only when
its target is met.

| stage | content | target |
|---|---|---|
| E0 | `** k` (constant `k`) and `.sqrt` on `Int`/`Num` in loop kernels | `$s += ($_ - 3) ** 2` and `($_*$_+1).sqrt` loops native |
| E1 | carried objects; accessor reads and inlined numeric method kernels on them (D3, D4) with entry and poll guards (D5) | `$s += $p.x` and `$s += $p.m($_)` loops native |
| E2 | virtual objects (D2), `GetBareWord` type values, the exit/bail materialization (D6) | `method-call`'s loop ≤ 100 Ir per iteration |
| E3 | `MUTSU_KERNEL=off` differential over `t/oo` and roast S12, a guard-stress mode (every guard fails once per entry) and an invalidation matrix (augment, `add_method`, wrap, MRO change, `EVAL` of a subclass, a rebinding of the class name) applied mid-loop, single- and multi-threaded. A double-execution matrix: an iteration that stores an element, updates a carried slot and builds a virtual object, then bails late (an `Int` overflow in an inlined kernel, a poll-time guard change), must leave the same arrays, slots and output as the generic loop | part of E1 and E2's PRs |

The close condition is `method-call@section+jit` ≤ 2x rakupp on the bench CI median, at least
3 commits after E2 lands.

## 6. Alternatives considered

- **ADR-19537 S4 alone**, inlining leaf kernels at each call site. Not chosen as the main path:
  it removes about 1,500 of 6,600 Ir here, and the construction and declaration stay. Its
  inlining is reused here (D4).
- **General escape analysis in the bytecode JIT**, with deopt to materialize objects at any
  escape. Rejected for now: it needs frame-state maps and materialization at every exit from
  compiled code (ADR-19315 §3's whole list) for a gain the loop kernel gets without them.
- **Cheaper allocation only** (ADR-19510, an instance in one allocation; a free-list per class).
  Necessary for escaping objects but not sufficient: the instance's allocation, initialization and
  drop are about 600 Ir of the 2,050, and the call and declaration costs remain.
- **Escape analysis in the bytecode compiler**, without run-time type information. Rejected: the
  compiler cannot know that `Point.new` is the default constructor or that `.x` is a generated
  accessor; both depend on run-time facts (augment, wraps, MOP) that only the caches know.
- **Do nothing.** mutsu is within 3x of rakupp where objects escape, and ahead on polymorphic
  sites. The maintainer chose to pursue elision (2026-12-16).

## 7. Risks

1. **An escape the closed list misses.** The list is of admitted uses, not of escapes: a use
   it does not name declines. E3's differential and the invalidation matrix test it.
2. **A guard that misses a source of change.** The guards are the ones the IC, the construction
   memo and the bareword memo already rely on, checked earlier. The poll re-check bounds the
   window for other threads. The guard-stress mode exercises every fallback.
3. **Num exactness.** Every inlined numeric op calls the method kernel's own routine, so both
   executors share one implementation (AGENTS.md's one-routine rule).
4. **Compile cost and code size.** Inlining is bounded by the method kernel's own size limit and a
   per-loop limit on inlined sites (as `MAX_CALLS`).
5. **Observability.** `DESTROY` classes are excluded (D2). Allocation counts and memory use
   change, which no Raku program can observe except through `DESTROY` or a profiler. The profiler
   already disables kernels (ADR-19288 D2).

## 8. Open questions

- Whether E2 should admit a virtual object stored into a second body-local slot (`my $q = $v`),
  which rakupp handles. The first version declines it.
- Whether carried-object reads should be hoisted to entry once E1 is measured. That would need
  this ADR amended for D6's thread argument.
