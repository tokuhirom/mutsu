# ADR-22513: Loop kernels carry plain `Str` values in owned lanes

- **Status**: Accepted (2026-12-17, tokuhirom)
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22513](https://github.com/tokuhirom/mutsu/issues/22513)
- **Related**:
  - [ADR-19288](19288-native-int-num-kernels.md): native kernels, the closed op list (D1), entry
    guards (D2), bail and rerun (D4/D5) and loop kernels. This ADR adds a lane kind.
  - [ADR-19681](19681-loop-kernels-carry-append-only-str-slots.md): the append-only `Str` slot
    (`SlotKind::StrLen`). This ADR covers the slot that is *overwritten* with a new string.
  - [ADR-22416](22416-loop-kernels-scalar-replace-non-escaping-objects.md): carried objects and
    inlined leaf method kernels (D4), which are numeric only (D7 lists "`Str` kernels" as not
    decided). This ADR decides them.
  - [ADR-19537](19537-jit-specialized-method-calls-and-construction.md): S4 (leaf inlining). For
    loops, ADR-22416 folded S4 in; this ADR extends that fold to `~`.
  - [ADR-22434](22434-store-gate-epoch-for-scalar-stores.md): rejected; its measurement is the
    evidence in §1.2.
  - [ADR-12814](12814-concurrency-memory-safety-follows-rakudo.md): concurrency (§D6).

## 1. Context

### 1.1 The gap

#22481's row, a loop that stores the string an ordinary method returns:

```raku
class C { has $.v = "a"; method m() { $!v ~ "x" } }
my $o = C.new;
my $t = 0;
my int $i = 0;
while $i < $n { $t = $o.m(); $i = $i + 1 }
```

Release build, per iteration, N = 1M vs 3M (2026-12-17): mutsu 153.8 ns, rakudo 53.8 ns (2.9x).
The same loop with `method m { 1 }` runs in 0.7 ns, because the loop kernel inlines the method
(#22463, ADR-22416 D4). With a `Str` body, no kernel can take the loop: no lane holds a `Str`
value, and inlined method kernels are numeric only (ADR-22416 D7).

### 1.2 Where the iteration goes, and why removing one layer does not reach parity

About 2,700 Ir per iteration (callgrind slope, profiling build, after #22480):

| part | Ir |
|---|---:|
| the call: borrowed direct arm, entry checks, the method kernel's stack VM, KV conversions | ~750 |
| storing the result into `$t` (`set_local_lean`, metadata lanes, `CheckReadOnly`) and the `my int $i` update shim | ~600 |
| `$!v ~ "x"` (join, inline result body, allocation) | ~400 |
| the `$!v` read (attribute lock, clone) | ~100 |
| loop driver, refcounts, nanbox kind probes | the rest |

Each layer removed alone was measured or estimated and set aside:

- ADR-22434 (fold the store guards): at most ~130 Ir (~5%), rejected.
- Fusing the call result straight into the local store: ~120 Ir (~4%).
- ADR-19537 S4 in the JIT body (lower the kernel into CLIF): ~400-500 Ir (15-20%), still ~2.4x.

The loop kernel removes the first two rows and most of the last at once: inside a kernel there is
no call frame or site dispatch, the loop counter is a machine word, and a slot's store checks run
once at entry, because the admitted region runs no user code (ADR-19288 D2). What is left per
iteration is the work itself: one attribute read and one concatenation. That is the only shape of
change that removes enough.

## 2. Decision

### D1. A `Str` value lane (`SlotKind::Str`)

A local slot that the region assigns with `=` (`SetLocal`) and that holds a plain `Str` at entry,
whose every assignment in the region is of a `Str`-typed expression (D2), is a *`Str` value slot*.
Its kernel word is the bits of an owned `Value` (one strong reference held by the kernel).

- **Entry.** The slot must pass the same checks the lean scalar store asks today
  (`metadata_clear_except_type`, no type constraint, no container or Proxy in the slot or in the
  frame's overlay, not readonly, not a `state` or `our` variable). Nothing in an admitted region
  can change any of them (ADR-19288 D2), so asking once is the per-iteration answer. The kernel
  takes a clone of the slot's value.
- **Write.** An assignment replaces the current word; the previous current word is released unless
  it is the iteration's start word (below).
- **Exit.** The current word is stored into the slot once, through the ordinary scalar store
  (`exec_set_local_op`), so the frame ends as the generic path would leave it.
- A slot the region also reads as an append target (`~=`) stays `StrLen` (ADR-19681); a slot both
  overwritten and appended is declined. Other value kinds (`Rat`, objects) are not in this
  decision (D7).

### D2. The `Str` operations a region may compute

Closed list, extended from ADR-19288 D1 / ADR-19681:

- a `Str` constant; a read of a `Str` value slot;
- `~` (`Concat`, `StringConcat`, a fused chain) over `Str` constants, `Str` value slots, `Int`
  lanes and the results of these, through the one `str_prim` implementation (AGENTS.md "one
  implementation"), as a helper that returns an owned `Value`. A `Num` operand declines (its
  `.Str` formatting is a separate primitive and stays generic for now);
- `eq` / `ne` of two such values, giving a `Bool` that may feed a branch;
- `.chars` of such a value, giving an `Int` lane;
- an inlined method kernel whose result is `Str` (D3).

`~` and `eq` are subject to the gates the method kernel's `~` asks today (`kernel_concat_ok`: no
user `infix:<~>` in scope, no user `^find_method`), checked at entry with the other gates.

### D3. Inlined `Str` method kernels

ADR-22416 D4's inlined programs (`ObjInline`) gain `Str` values:

- a scalar attribute read of a carried object whose value is a plain `Str`, through a helper that
  reads under the attribute lock (as `loop_obj_read` does for `Int`/`Num`) and returns an owned
  word, declining for any other value;
- `Str` constants and `~` among the program's values, as in D2.

The inlined method's admission is unchanged otherwise: the method kernel's closed op list, the
receiver a carried object, its entry recorded under the guards of ADR-22416 D5.

### D4. Bail and rerun

ADR-19288 D5's per-iteration rerun holds. A `Str` value slot keeps two words: the iteration's
*start* word and the *current* word. A write releases the current word when it is not the start
word. At the end of an iteration the start word is released and the current word becomes the
start word. On a bail, the current word is released (if not the start word) and the start word is
written back to the slot, so the generic path reruns the iteration from the values it began with.
A `Str` produced and dropped inside an iteration is not observable (no identity, no `DESTROY`),
so building it twice on a rerun is not either.

### D5. What a helper may do

Every `Str` helper (concat, attribute read, `eq`, `.chars`) is a leaf: it allocates at most the
result string, runs no user code, takes no lock but the attribute lock of D3, and declines with
no effect when an operand is not the plain value the kernel was compiled for. A decline bails the
iteration (D4).

### D6. Threads

A carried object's `Str` attribute is read under its lock per use, never hoisted (ADR-22416 D6).
The `Str` values themselves are immutable and reference counted with atomic counts, so a value
shared with another thread is safe to hold. The slot itself is this frame's local; another thread
can only reach it through a closure, and a region that creates or calls a closure is not admitted.

### D7. Not in this decision

- Value lanes for other boxed kinds (`Rat`, `Num` formatting into `Str`, objects as values).
- `Str` methods other than `.chars` (`substr`, `uc`, ...). Each is a later, separate addition to
  the closed list, through its `str_prim` routine.
- The bytecode JIT body (S4 outside loop kernels). A call outside a kernelizable loop keeps
  today's path.

## 3. Cost and benefit

Expected per iteration of §1.1: one attribute read (~100 Ir), one concatenation with a short
inline result (~200-300 Ir, mostly the allocation), one release of the previous value (~30 Ir),
and the native loop (~15 Ir): about 350-450 Ir, against ~2,700 now. At this box's ~18 Ir/ns
that is about 20-25 ns against rakudo's 54 ns. The estimate is checked at stage V1 (§5) before
the rest is built.

The gain applies to every loop whose body computes strings from constants, `Int`s, other string
variables and leaf methods: key building, formatting, the `~` chains in loops that the bench
suites and modules use.

The cost is the risk ADR-22416 already carries: a source of observation or change the closed
lists miss gives a silent wrong answer. It is bounded the same way: only listed operations are
admitted, helpers decline instead of guessing, and each stage lands with a `MUTSU_KERNEL=off`
differential test and a double-execution (bail-on-every-iteration) test. The refcount handling
in D4 is new: a leak or a double release would show as a wrong count in the debug build's
refcount assertions and in the GC tests, which the stage tests run under.

## 4. Stages

| stage | content | exit target |
|---|---|---|
| V1 | `SlotKind::Str` value slots, `~` of constants/slots/`Int` lanes, D4 bail handling, entry checks, exit store | `$t = $a ~ "x"` loop ≤ 500 Ir/iter (from ~2,000); otherwise stop and report |
| V2 | inlined `Str` method kernels (D3): `Str` attribute reads, `~` in `ObjInline` | #22481's row ≤ 1.0x rakudo (release) |
| V3 | `eq` / `ne` / `.chars`; the differential and forced-bail tests over every op of D2 | no new failures in the differential suite |

## 5. Alternatives considered

- **Lower kernels into the JIT body (ADR-19537 S4) only.** Keeps the frame-level store and loop
  costs: ~15-20%, not parity (§1.2).
- **Make each store guard cheaper (ADR-22434).** ~5%, rejected.
- **A general escape-analysing optimizer over all bytecode.** Covers more, but is a far larger
  change with its own deopt story; the loop kernel already has the closed lists, guards and rerun
  this needs.

## 6. Risks

- A miscompile through a missed observer of the slot (§3). Mitigated by the closed lists and the
  differential tests.
- Refcount errors in the lane handling (D4). Mitigated by keeping all of it in two helpers (write,
  iteration end) and one exit/bail path, with debug assertions.
- A region that bails often pays the entry checks repeatedly; ADR-19288's bail streak already
  turns such a kernel off.

## 7. Open questions

- Whether `Num` operands of `~` should join D2 once `Num`'s `.Str` is a `str_prim` routine.
- Whether the owned-word lane should become the general "boxed value lane" for `Rat` and objects
  (D7), or each kind should get its own.
