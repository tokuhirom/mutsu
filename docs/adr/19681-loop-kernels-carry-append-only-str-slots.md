# ADR-19681: Loop kernels carry append-only `Str` slots, rolled back by truncation on a bail

- **Status**: Accepted (maintainer (via orchestrator chat, 2026-11-29); recorded in [#19687](https://github.com/tokuhirom/mutsu/pull/19687#issuecomment-7264817526); proposed 2026-11-29)
- **Amendment D6** (the run holds the buffer): Accepted (maintainer (via orchestrator chat, 2026-12-01); recorded in [#19745](https://github.com/tokuhirom/mutsu/pull/19745#issuecomment-7302098753); proposed 2026-12-01). It revises D2 and takes up an alternative §6 rejected.
- **Issue**: [#19681](https://github.com/tokuhirom/mutsu/issues/19681)
- **Related**:
  - [ADR-19288](19288-native-int-num-kernels.md): native kernels. This ADR answers its §6 open
    question ("whether kernels should admit a `Str` slot") for one shape, and extends D5's
    per-iteration rerun contract the way its amendment A1 extended it for element stores.
  - [ADR-19540](19540-deoptimization-is-not-ruled-out.md): deopt is allowed where justified. This
    design does not need it: the bail-and-rerun contract stays, and the only new state to restore
    is one integer per slot.
  - [ADR-0117](0117-str-methods-and-nqp-ops-share-one-routine.md): one implementation per
    primitive. The kernel appends through the same `Value` append primitive as
    `OpCode::ConcatAssignLocal` (`try_append_str_nfc_in_place` / `str_appended_nfc`).
  - [ADR-0120](0120-str-payload-may-be-a-lazily-flattened-strand-list.md): the `Str` representation (flat buffer, strand
    list, slice). Unchanged here.

## 1. Context

`benchmarks/string-concat.raku` (`for ^150000 { $s ~= 'x' }` in a sub) is the widest JIT-on gap
against Raku++ v5.9.0: `string-concat@section+jit` is **10.4x** (0.0073 s against 0.0007 s; bench
CI, Xeon 6975P, main 3f04da3f). Callgrind puts one iteration at **~1,090 instructions**, and none
of them is copying — the in-place append of #8695/#8725 already grows the buffer where it stands:

| per iteration | Ir |
| --- | ---: |
| `for` driver (`exec_for_loop_int_range`, writeback, stack truncate) | ~207 |
| JIT body re-entry (`run_range_polled`, `try_enter_range`) | ~140 |
| `CheckReadOnlyModify` and `LoadConst` shims | ~137 |
| `ConcatAssignLocal`: gates (`set_local_scalar_fast_metadata_clear` 169, env probe, `user_infix_override`, view tests, ...) | ~493 |
| `ConcatAssignLocal`: the append itself | ~94 |

So the cost is fixed per-layer overhead around a cheap append. A rope or strand representation
would not remove any row of this table; a loop that does not go through the layers at all would.
ADR-19288's loop kernels are exactly that, but they carry only `Int` and `Num` slots, so a body
with `$s ~= 'x'` declines the kernel. rakupp's loop kernels have string slots (ADR-19288 §6).

## 2. Decision

### D1. The shape

A loop kernel admits a local slot as an **append-only `Str` slot** (`SlotKind::StrLen`) when:

- at entry the slot holds a plain `Str` (an allomorph, a mixin, a container, an undefined value or
  an `Int` declines that entry);
- the region's only uses of the slot are `ConcatAssignLocal(slot, _)` (`$s ~= …` and
  `$s = $s ~ …`) whose right-hand side is a **`Str` literal whose append cannot compose with the
  text before it** — `StrAppendPlan::for_suffix` classifies it as `Direct` with the text unchanged
  (every ASCII literal; any literal starting at a normalization boundary that is already NFC). A
  combining literal (`"\x[301]"`) declines at compile time;
- any other use — a read (`$s.chars`, `GetLocal`), a plain store, `++` — declines at compile time
  (the typing pass's `readable` refuses the kind);
- the slot is untyped (the existing carried-slot rule) and passes, at entry, every gate
  `ConcatAssignLocal`'s in-place path asks per append: plain scalar store slot, no user
  `infix:<~>`, the scalar-store metadata lanes clear, no shared cell or Proxy under the name, no
  env mirror (a slot captured by a closure declines), not an attribute's slot. The list is one
  function (`Interpreter::concat_in_place_gates`), shared by the opcode and the kernel entry, so
  the two cannot drift.

### D2. Representation inside the kernel

The string **stays in its local slot**; the kernel never holds a `Value`. Its machine word is the
buffer's **byte length**, carried, snapshotted and written out like any other carried word. Each
append is a call of `kernel_str_append(interp, code, slot, const, len)`, which declines (bails the
iteration, with no mutation) unless the slot still holds a `Str` exactly `len` bytes long, and
otherwise appends the literal through the shared primitive — in place when the slot holds the
buffer alone, by copying once when it is shared (`my $b = $s` before the loop keeps the old text).
The kernel then adds the literal's byte length to the word.

### D3. Bail: truncate to the iteration's starting length

D5 reruns a bailed iteration generically from its start, so whatever the iteration appended
before the bail must be undone. The snapshot the kernel already takes of each carried word at the
iteration start is that iteration's starting length; on a bail the entry truncates the slot's
buffer back to it (`Value::truncate_str_to`). Because only non-composing literals are admitted,
every byte before each join is untouched, so the prefix is exactly the earlier string, NFC
included. Nothing is reconstructed mid-iteration, so this is bail-and-rerun, not deopt
(ADR-19540 is not needed).

### D4. What does not change

- The `Str` representation (ADR-0120). A strand or slice body at entry is flattened by the first
  append, as `ConcatAssignLocal` does today.
- The generic `ConcatAssignLocal` path, the JIT shims and the loop drivers. The per-iteration
  driver re-entry is being removed separately for bodies that no kernel admits (#19537, E6's
  `LoopBodyEntry`); a kernel-admitted loop does not reach the driver at all, so the two are
  orthogonal.
- `MUTSU_JIT=off` (the plain bench series) gets no kernels, as before; `MUTSU_KERNEL=off` disables
  this lane with the rest.

## 3. Consequences

- `for ^n { $s ~= 'x' }` runs as one native loop with one helper call per iteration.
- The per-append gates are asked once per loop execution instead of once per append.
- **Testing.** `t/control/loop-kernel-str-append.t` runs a fixture of shapes three ways (kernels
  on, `MUTSU_KERNEL=off`, `MUTSU_JIT=off`) and requires identical output: the plain and the
  `$s = $s ~ …` accumulation, a bail after two appends in one iteration (rolled back, then rerun),
  a non-ASCII boundary literal, a composing literal (declined), an alias, `Int`/undefined/typed
  seeds (declined), a read inside the loop (declined), a closure capture (declined), a mixed
  `Int` accumulator, a nested loop and a `while`. It also checks that kernels were compiled,
  entered and bailed, so the test is not vacuous.

## 4. Risks

| risk | handling |
|---|---|
| A bail leaves an appended suffix behind, so the rerun appends it twice | D3: the length word is snapshotted per iteration like every carried word; the test's `bail` shape appends twice before an overflow |
| The append would compose with the previous text, so truncation would not restore it | Only `Direct`-unchanged literals are admitted, decided at kernel compile time |
| A gate the opcode asks per append changes during the loop | Every gate is a latch, chunk metadata or the env binding of the name; each changes only when code runs, and a kernel runs none (the same argument as A1's element-store entry checks) |
| The helper sees a different string than the kernel expects | It checks the byte length on every call and declines on a mismatch |

## 5. Open questions

- **Non-literal appends** (`$s ~= $i`, `$s ~= $x.Str`, `$s ~= $other-str`). The rollback stays
  the same length truncation; what changes is what the helper appends and what it must refuse.
  An `Int` operand is the natural next step: the region already holds it as a machine word, its
  decimal text is ASCII (so always a non-composing `Direct` append), and stringifying it is the
  built-in `Int.Str`, which a kernel can call only while no user `Str`/`Stringy` override of `Int`
  exists — an entry check of the same kind as the `.Num` method-site check. A `Str` operand from
  another slot needs that slot to be carried too (as a read-only `Str` slot, a new kind whose
  entry check is a plain `Str`), and its append is composing whenever its first character is not
  at a normalization boundary, which can only be decided per append: the helper would decline
  (bail) on a composing value, and the rerun handles it generically. `$x.Str` on anything but a
  machine word is a method call, which a kernel does not run; those stay on the generic path. Each
  of these is a separate, measured extension of D1's admission list, not part of this ADR.
- **The helper's own cost.** About 250 instructions remain per append: two `Str` views (the
  constant and the slot), the length check and a one-byte `memcpy`. Passing the literal's bytes
  to the helper directly, or appending ASCII literals inline after one uniqueness check per
  iteration, would cut it further; measure it before adding either.

## Amendment 2026-12-01 (Accepted): D6, the run holds the slot's buffer

### Context

After #19699 and #19734 the append helper costs ~64 instructions per one-byte append. One
instruction dominates its wall-clock time: `Arc::get_mut`, which every in-place append uses to
learn that the slot holds its buffer alone. It locks the weak count with a compare-exchange, and it
must, because a `Weak<StrBody>` can exist (the grapheme-index cache and regex match targets hold
them). Measured outside mutsu, `Arc::get_mut` plus a one-byte push takes ~10.5 ns per append,
against ~3 ns for the push alone. 150k appends spend ~1.1 ms of the ~1.5 ms
`string-concat@section` in that one instruction.

### Decision

D2 changes. The string no longer stays in its slot for the whole run.

- **The first append of a run takes the buffer out.** When the slot holds a flat buffer of the
  expected length alone (one `Arc::get_mut`), `Value::take_unique_flat_str` moves the `String` out
  and leaves the slot an empty flat `Str`. The run's `LoopCtx` holds the buffer
  (`vm_kernel_str::HeldStr`).
- **Every later append to that slot is a plain `String` push** on the held buffer, after the same
  length check. No reference count is asked.
- **The buffer goes back into its slot** (`Value::restore_taken_str`) at every point where
  anything but the region could look at the slot:
  - the run's end, normal or bailed. The put-back comes before D3's rollback, which then truncates
    the slot as before.
  - every poll (`loop_poll`), the one point in a run where non-region code runs (GC safepoint,
    profiler);
  - every append the held buffer cannot serve (another `Str` slot, an unexpected length), before
    the general path runs.
- **The general path is unchanged.** A shared buffer, a strand list or a slice is copied once by
  the shared primitive (ADR-0117). The copy is unique, so the next append takes it.

This needs no `unsafe`. Nothing can observe the slot while the buffer is out, for the same reasons
D1 gives: the region's only op on the slot is the append, D1's entry gates exclude env mirrors,
attributes, shared cells and Proxies, and the poll puts the buffer back first. If a future change
broke that, a reader would see `""` (wrong, but memory-safe), and the put-back would find the slot
no longer the unique empty `Str` it left. Debug builds assert at that point; release builds keep
the text by storing a fresh `Str`.

§6 rejected "carry the string in the kernel as an owned buffer" because "the kernel would then
hold a `Value` across its back-edge polls, which ADR-19288 D4 rules out". This design holds a
`String`, not a `Value`, and puts it back before each poll. D4's premise ("a kernel frame holds no
`Value`, so it can park and a collection can run under it") still holds.

### Measurements

Local 4-core container, `string-concat@section`, 21 runs, two interleaved rounds:

| binary | min (ms) | median (ms) |
| --- | ---: | ---: |
| #19734 (release) | 1.42 – 1.44 | 1.53 – 1.55 |
| D6, owned buffer (profiling build) | **0.51 – 0.53** | 0.56 – 0.82 |
| rakupp v5.9.0, same container | ~0.97 | ~1.00 |

Callgrind: ~95 → **~71 Ir** per iteration.

### Alternatives

- **A per-run uniqueness proof** (#19741). The string stays in its slot. The first append's
  `Arc::get_mut` records the body's address in `LoopCtx`, and later appends to the same address
  read the body through an `unsafe` accessor without the counts; a poll or the general path drops
  the proof. Rejected: it **narrows the memory-safety margin** (the same admission argument, if
  ever broken, becomes undefined behaviour instead of a visible empty string), and **the safe
  design above has the same effect**. It measured 0.79 – 0.88 ms (min) and ~110 Ir.
- **Checking the counts with plain loads** (`strong_count == 1 && weak_count == 0`) on every
  append. Unsound: a `Weak` on another thread can upgrade between the two loads, which is why
  `Arc::get_mut` locks the weak count.
- **A `Str` body without a weak count** (a `triomphe`-style `Arc`). `Weak<StrBody>` has real
  users (the grapheme index, regex match targets), so this would be a representation change
  (ADR-0120), far larger than this gap.

## 6. Alternatives considered

- **Rope/strand representation for `~=`.** Rejected for this gap: copying is not the cost (§1),
  and every reader (`.chars`, `substr`, regex, `index`) would pay for it.
- **Only shave `ConcatAssignLocal`'s gates.** Worth doing on its own for every `~=` outside a
  kernel, but it removes at most ~45% of an iteration; the driver and shim layers stay.
- **Carry the string in the kernel as an owned buffer** (move it out of the slot at entry, put it
  back at exit). Saves the slot access per append, but the kernel would then hold a `Value`
  across its back-edge polls, which ADR-19288 D4 rules out ("a kernel frame holds no `Value`").
- **Snapshot the whole string per iteration.** O(n) per iteration; the length is enough.
