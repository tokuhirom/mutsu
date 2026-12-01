# ADR-19681: Loop kernels carry append-only `Str` slots, rolled back by truncation on a bail

- **Status**: Accepted (maintainer (via orchestrator chat, 2026-11-29); recorded in [#19687](https://github.com/tokuhirom/mutsu/pull/19687#issuecomment-7264817526); proposed 2026-11-29)
- **Amendment D6** (per-run uniqueness proof): Proposed 2026-12-01, awaiting the maintainer's approval, because it adds an `unsafe` access on a memory-safety boundary.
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

## Amendment 2026-12-01 (Proposed): D6, a per-run uniqueness proof

### Context

After #19699 and #19734 the append helper costs ~64 instructions per one-byte append. A single
item dominates its wall-clock time: `Arc::get_mut`, which every in-place append uses to learn that
the slot holds its buffer alone. `Arc::get_mut` takes the weak count with a locked
compare-exchange (it must, because a `Weak<StrBody>` can exist: the grapheme-index cache and
regex match targets hold them) and then stores it back. That is three instructions, but a
serializing atomic. Measured outside mutsu, `Arc::get_mut` + a one-byte push takes ~10.5 ns per
append, against ~3 ns for the same push after two plain loads. 150k appends spend ~1.1 ms of the
~1.5 ms `string-concat@section` in that one instruction.

### Decision

The helper asks `Arc::get_mut` once per **run** instead of once per append. When the checked probe
(`Value::try_push_direct_proving`) appends, the helper records the body's address in the run's
`LoopCtx` (`str_proven`). A later append whose slot still has its body at that address pushes
through `Value::push_direct_proven`, which reads the body through the pointer without the
reference counts (`NanBox::str_body_mut_proven`, an `unsafe fn` with a `// SAFETY:` argument).

The proof stays valid because nothing can create a reference to that body between the proof and
the append:

1. At the proof the `Arc` had no other strong and no weak reference (`Arc::get_mut` succeeded), so
   the only way to the body is this thread's local slot. No other thread can reach a frame local
   with no env mirror.
2. D1's entry gates hold for the whole run. The slot has no env mirror, is not an attribute's, and
   has no shared cell or Proxy under its name, so no closure, attribute or container shares it.
3. The region reads no append-only slot: D1 admits only the append on one, and the helpers never
   clone the value.
4. The only point in a run where anything other than the region runs is the poll (GC safepoint,
   profiler). `loop_poll` clears the proof, and every run starts with none.
5. Only the helper's general (copying) path replaces the slot's value, and it clears the proof
   first, so a new body that the allocator places at the freed address is never mistaken for the
   proven one.

Debug builds assert, on every proven append, that the strong count is 1 and the weak count 0.

### What would break it

Any future change that lets a kernel region read an append-only slot, clone its value, run user
code between appends without a poll, or store the slot's value anywhere else breaks argument 3 or
4. The proof's comment in `vm_kernel_str.rs` lists the conditions, and the typing rule
(`append_typed`, D1) is the one place that admits ops on a `StrLen` slot.

### Measurements

Release-equivalent builds, local 4-core container, `string-concat@section`, 21 runs interleaved:
**1.39 ms -> 0.79 ms** (minimum) and 1.53 -> 0.94 / 1.55 -> 0.88 ms (median), against
rakupp v5.9.0's ~0.97 ms on the same container. Instructions rise slightly (~95 -> ~110 Ir per
iteration, from the address check and the context loads), but the locked operation is gone.

### Alternatives

- **Check the counts with plain loads** (`strong_count == 1 && weak_count == 0`) on every append.
  Unsound on its own: a `Weak` on another thread can upgrade between the two loads. That is why
  `Arc::get_mut` locks the weak count.
- **Move the `String` out of the slot for the run.** This is the owned-buffer alternative §6
  rejected. It is sound, but it needs the bail and exit paths to put the buffer back, and every
  helper that might see the slot to know it is empty.
- **A `Str` body without a weak count** (e.g. a `triomphe`-style `Arc`). `Weak<StrBody>` has real
  users (grapheme index, regex match targets), so this would be a representation change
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
