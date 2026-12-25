# ADR-18034: Loop kernels admit the ordinary spelling of a loop: typed variables, `last` and `next`, `loop`, and rare branches they cannot run

- **Status**: Proposed (2026-12-25)
- **Issue**: [#18034](https://github.com/tokuhirom/mutsu/issues/18034) and
  [#12151](https://github.com/tokuhirom/mutsu/issues/12151)
- **Extends**: [ADR-19288](19288-native-int-num-kernels.md) (native `Int`/`Num` kernels: the closed
  op list of D1, the bail and rerun of D4, the loop kernels of D5)
- **Related**: [ADR-22521](22521-loop-kernels-hold-small-rats.md) and
  [ADR-22513](22513-loop-kernels-carry-str-value-lanes.md) (earlier additions to the list)
- **Timing**: implementation starts when performance work resumes.

## Context

A loop kernel runs a loop over machine integers and floats at 20-60 instructions per iteration. It
admits a loop only if every op of the body is on a closed list. The list was grown from benchmark
programs, and it misses spellings that ordinary Raku code uses. Any one of them sends the whole
loop back to the general path.

Instructions per iteration of `for 1..$n -> $i { ... $s += ... }` with one thing changed (callgrind
slope between 3,000 and 9,000 iterations, release build, `main` at da63c462; "prototype" is this
ADR's D1-D3):

| body | today | prototype |
| --- | ---: | ---: |
| `my $m = $i + 1` (admitted today) | 34 | 28 |
| `my Int $m = $i + 1` | 4,646 | 29 |
| `my int $m = $i + 1` | 3,157 | 29 |
| `my num $m = 1e0` | 3,218 | 25 |
| `my int $m; $m = $i` | 3,655 | 23 |
| `-> int $i` or `-> Int $i` | 899 | 22 |
| `last if $i == -1` | 593 | 24 |
| `next if $i == 5` | 594 | 25 |
| `last if` in a `while` | 991 | 14 |
| `if $i > 3 && !($i == 7)` | 867 | 31 |
| nested `loop (my $j = 0; $j < 2; $j++)` | 5,795 | 63 |
| nested `loop { ...; last }` | 2,747 | 27 |

Writing a type on a variable, which a reader expects to make code faster, makes this loop 90 to 130
times slower.

Two issues need these. #12151 is a nested `loop` with a `my int` and a `last` inside
`for 1..N -> int $i`. #18034 is Red's scan of 1.1 million code points, which also calls
`nqp::getuniprop_int` and, about once in 1,700 iterations, pushes a list onto an array. #18034's own
notes say that trimming the declaration ops one by one can gain a few hundred instructions at most,
and that the declaration has to become one slot store in native code.

## Decision

**D1. Typed variables and parameters.** The list gains the ops of a typed declaration
(`SetVarTypeScoped`, `TypeCheck`, the type-checked `SetLocalDecl`, with or without an initializer)
for the types `int`, `int64`, `Int`, `num`, `num64` and `Num`.

- The kernel already knows whether each value is an `Int` or a `Num`, so the type check is settled
  when the kernel is compiled. If the kinds agree, it costs nothing. If they do not, the loop
  declines, and the general path raises the exception.
- A `Bool` stored into an `int` becomes 0 or 1, as the general store does it. A `Bool` stored into
  an `Int` declines, because the variable then holds a `Bool`.
- Later assignments keep the slot's kind, which ADR-19288 already requires.
- An integer range with an `int` or `Int` parameter is admitted. Its items are always `Int`s, so
  neither the type check nor junction autothreading can apply to them.
- The type name must mean the built-in type. The kernel's entry asks what the general path's type
  check asks (whether the name is a plain built-in in this scope) and declines otherwise.
- The narrow and unsigned types (`int8`, `uint`, ...) wrap at other widths and stay off the list, as
  do types with a smiley, subsets and coercions.

**D2. Loop control.** `next` and `last` without a label are jumps inside the kernel.

- `next` goes to the end of the body; in a C-style loop, to its step.
- `last` leaves the innermost loop. For the kernel's own loop, the iteration that ran `last` is
  complete: its buffered writes are committed and the driver is told that the loop has finished.
- Labels, `redo`, and `next`/`last` with a value stay off the list. A loop with `NEXT` or `LAST`
  phasers is declined, as today.
- A C-style `loop` nested in a kernel is lowered as the nested `while` is, with its step at the end
  of the body. `!` and a constant `True` join the list.

**D3. Integer Unicode property lookups.** `nqp::getuniprop_int` and `getuniprop_bool` on two `Int`s
are a call to the function the general path uses, `uniprop_int_direct`. A property it does not
support bails.

**D4. An op off the list inside a branch is a bail point.** Today one unlisted op declines the loop,
even if it runs once in a thousand iterations. With this change, an unlisted op that some admitted
jump goes around compiles to a bail. The general path reruns that iteration, exactly as it does for
an overflow. An unlisted op that no jump goes around still declines the loop, since it would run in
every iteration.

- The scan that collects the loop's slots and the typing pass must agree on which ops are skipped.
  The scan decides, and passes the list on; the typing pass does not decide again.
- Nothing new is needed for correctness. A bail already restores the slots as they were when the
  iteration started, and ADR-19288 A1 already limits element stores so that a rerun repeats them.

**D5. A loop that bailed goes back into its kernel.** Today a bail sends the rest of the loop to
the general path. With this change the driver runs the bailed iteration generically and enters the
kernel again.

- After a run of at least 16 iterations it enters at the next iteration.
- After a shorter run it first waits: 16 iterations, then twice as many after each further short run,
  up to 4,096. A productive run resets the wait. A loop that takes the rare branch all the time
  therefore pays for a short attempt every 4,096 iterations.
- Giving up after one short run is not enough. #18034's loop meets such a stretch at U+0100, where
  upper and lower case letters alternate, and has 1.1 million code points left after it.

`MUTSU_KERNEL=off` keeps switching all of this off.

## Prototype results

The numbers of the first table are the prototype's. All 12 changed spellings print what they print
today, and what rakudo prints.

| program | today | prototype | rakudo |
| --- | ---: | ---: | ---: |
| #18034's loop, instructions per iteration (20,000 to 40,000) | 4,193 | 163 | |
| #18034's loop over all 1,114,111 code points | 0.30 s | 0.028 s | 0.31-0.37 s |
| #12151's loop, 2,000,000 iterations | 0.76-0.77 s | 0.003 s | 0.22-0.23 s |

#18034's loop finds its 673 ranges in all three. It enters its kernel 76 times and bails 75 times.
With the rule "one short run ends it" it bailed once, near U+0100, and ran the rest at today's speed.

Re-entry costs nothing measurable. A loop of 300,000 iterations that pushes a list every *k*-th
iteration:

| *k* | today | prototype | rakudo |
| ---: | ---: | ---: | ---: |
| 2 | 0.39-0.46 s | 0.38-0.39 s | 0.27-0.32 s |
| 16 | 0.08 s | 0.08 s | 0.19 s |
| 17 | 0.08 s | 0.08 s | 0.19 s |
| 1,000 | 0.036 s | 0.011 s | 0.19 s |

The 2,644 files under `t/` that contain a loop or a typed variable pass.

The patch is not for merging. It has no check of the type name at entry (D1), and its scan and
typing pass each decide which ops to skip (D4).

## Completion

- #12151: its loop runs within 3x of rakudo, measured as in the issue.
- #18034: its standalone loop runs at 2,000 instructions per iteration or less.
- Every row of the first table runs in a kernel (`MUTSU_VM_STATS` reports an entry).

## Order of work

D1 and D2 first, since most code gains from them. Then D3, D4 and D5 together, which is what
#18034 needs. Each step can be merged by itself.

## Risks and how they are checked

- **A type error is lost.** The kernel never raises; it declines or bails. Tests assign a value of
  the wrong kind before, during and after a kernel run, use a user class named `Int`, and compare the
  exception and the variables with the general path.
- **Loop control goes to the wrong place.** Tests cover `next` and `last` in `for`, `while` and
  C-style loops, each nested in each, and the value of the loop variable after the loop.
- **A rare branch has an effect twice.** The rerun starts from the state before the iteration, so
  the branch runs once. Tests count the side effects of a branch reached after stores and appends in
  the same iteration.
- **Re-entry costs more than it saves.** Checked with loops that take the rare branch every 2nd,
  16th, 17th and 1,000th iteration, against the general path.
- Each test runs three ways, as ADR-19288 asks: kernels on from the first call, kernels off, and the
  JIT off.

## Alternatives considered

- **Make the declaration ops cheaper on the general path.** #22215 and #22197 did this and took
  #18034 from about 6,150 to 4,050 instructions. The issue records what is left as at most a few
  hundred more.
- **Emit the typed declaration inline in the bytecode JIT.** It helps loops that no kernel can run,
  and would still leave the loop's boxed values and per-op checks. The specializing tier
  (ADR-22739) already does this for routine bodies.
- **Admit `@ranges.push: (...)` itself.** It needs lists and boxed values in the kernel, for a branch
  that runs once in 1,700 iterations. D4 covers every such op at once.
- **Resume the general path in the middle of the iteration.** ADR-19288 D4 and ADR-0004 rejected it;
  a rerun needs no reconstruction of interpreter state.
