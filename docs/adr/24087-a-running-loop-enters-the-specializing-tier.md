# ADR-24087: A running loop enters the specializing tier

- **Status**: Accepted (2026-12-26, tokuhirom)
- **Issue**: [#24087](https://github.com/tokuhirom/mutsu/issues/24087)
- **Related**: [ADR-22739](22739-method-level-specializing-tier.md) (its D8 leaves this out and asks
  for a later ADR "from a measured row"; this is that ADR),
  [ADR-22989](22989-specialized-bodies-to-native-code.md) and
  [ADR-23196](23196-specializing-tier-for-subs-and-closures.md) (which leave it out too),
  [ADR-19288](19288-native-int-num-kernels.md) (loop kernels, which keep every loop they take today)

## Context

The specializing tier compiles the body of a routine after 200 calls. A loop runs in it only when
the routine around the loop is called that often. Two common shapes never are:

- a routine that is called once per document and loops over its characters (a tokenizer, a parser),
- a loop in the mainline of a script.

Such a loop runs op by op in its frame for as long as it lasts, unless a loop kernel takes it, and a
kernel takes no loop that calls a routine or a method such as `substr`.

Measured on main at PR 24152 plus PR 24164 (release build without PGO; ns per iteration):

| Loop | frame | prototype | rakudo |
|---|---|---|---|
| `<` loop of the tokenizer in #24087 (`substr` twice, one `my sub` call) | 1,449 | 825 | 429 |
| mainline, `$s = $s + $p.d($q)` | 272 | 113 | 768 |
| mainline, `my $w = @w[$i % 5]; %h{$w}++; $z += $w.chars` | 453 | 340 | 604 |
| mainline, `my $ch = $str.substr($k, 1); if $ch eq ',' ...` | 373 | 355 | 495 |

The document of #24087 that consists of `<` characters takes 1,350 µs with the prototype instead of
1,960 (rakudo 528). It is the only row of that issue that later calls cannot warm up.

## Decision

### D1. A hot `while` or `loop` continues in a specialized body

A loop that no kernel takes is compiled after 256 iterations. The compiled body is the loop's own
ops, produced by the same compiler as a routine's body. It starts at the boundary between two
iterations, so no half-finished expression has to be rebuilt.

Loops that a kernel takes never reach this step. The kernel is asked first, as today, because its
code is about ten times faster than a specialized body.

### D2. The frame's variables are handed over by value or through their cell

- A plain scalar that lives only in its slot is copied into the run at the start. It is written back
  when the loop ends, stops or throws.
- A variable that lives in a cell (a closure captured it, or it is bound with `:=`) is read through
  the cell and never copied.
- A scalar the frame did not declare itself, such as a parameter, is handed over only when it is
  readonly.

A loop is declined when it names a variable that code could reach in another way: one that is
mirrored in the environment for by-name access, an `our` or `state` variable, or one that a
reflective construct such as `EVAL` or `CALLER::` may name. The compiler already knows these facts
for the declaration fast path, and the same function answers here.

While the loop runs, the frame's slot keeps the old value of a copied variable. Nobody can read it:

| Reader | Why it never sees the slot |
|---|---|
| a closure or a nested sub, called from the loop | the compiler gives each captured variable a cell, so it is not copied |
| another thread (`start`) | its block is a closure too |
| a callee that asks by name (`CALLER::`, `callframe().my`, `EVAL`) | in a frame that such a construct can name, and for an `is dynamic` variable, the declaration fast path is refused, and the loop with it |
| `$_`, `$/`, `$!`, dynamic variables | they are not plain scalars by name, so they are never copied |
| the garbage collector | it finds garbage by trial deletion on reference counts, not from a list of roots. The copy holds a count, so its value stays alive. This follows from the design of the collector; the test only runs the loop with frequent collections |

### D3. The values are back in the frame before anything outside the loop runs

The write-back happens in the loop op itself, before it returns: at the loop's end, at a stop, and
when an exception or a control signal (`return`, or `next` and `last` of an outer loop) leaves the
body. `LEAVE`, `KEEP`, `UNDO` and `CATCH` blocks around the loop run after the loop op has returned,
so they see the final values.

A phaser or a `CATCH` inside the loop's body names the frame's variables by name. Such a loop is
declined when it uses those variables, and otherwise stops before that op. This holds for
`FIRST`, `NEXT` and `LAST` as well.

### D4. A stop returns to the loop op, and the wait before the next try doubles

When the body meets something it does not handle, it stops before that op, as a routine's body does.
The frame finishes the iteration from there. The loop may enter again later: after 1 iteration, then
2, 4 and so on up to 1,024. A loop that stops in every iteration therefore pays for an entry in one
iteration of 1,024. A run that reaches the loop's end resets the wait.

Measured with a loop whose every iteration has to stop: 489 ns per iteration with the tier and 486
without it (0.6%, the smallest of five runs of 100,000 iterations, repeated four times).

A variable whose kind changes on the way (`Int` to a big `Int`, a `Rat` or a `Str`) is one case of
this. The op that expected the old kind does not run; the frame runs it with the value it has, by the
general rules. A value is never converted to fit the compiled body.

The frame treats the variables that the run declared as fresh ones. It drops what an earlier
iteration left in the environment under their names: the cell of an array shared by assignment, or a
type constraint. The first prototype did not, and `$a = $b` then stored the `$b` of an older iteration.

### D5. The compiled loop belongs to the code, one per loop op

It is stored with the routine's other compiled forms, so the next call uses it from its first
iterations. It is compiled again when a type or routine is registered later, at most 8 times.

### D6. Suspension stays in the frame

A loop does not enter while a lazy `gather` waits for its next `take`, or while a task that can park
is running on the thread. A task that can park is a `start` block (or another block the thread pool
runs) that gives its worker thread back when it reaches an `await`, and goes on later, perhaps on
another worker. Both cases resume a frame at an op, and a specialized run has no such frame.

### D7. No new switch

`MUTSU_SPEC_TIER=off` turns this off together with the rest of the tier. `MUTSU_SPEC_TIER=why` prints
which loops were compiled, what made one decline and where one stopped. `MUTSU_SPEC_STRESS=1` stops a
run at the first op after an effect.

### Not included

`for` loops, `repeat` loops and entry in the middle of an iteration. `for` over a range or a list has
kernels for its common shapes. Each can be added on the same mechanism when a measurement asks for it.

## Alternatives considered

- **Compile the routine after fewer calls.** A routine that is called once has no later call to use
  the compiled body, so the threshold does not matter for these loops.
- **Count loop iterations towards the routine's 200 calls.** This helps the second call, not the
  running one. It leaves a mainline loop as it is.
- **Extend the loop kernels to calls.** Kernels run their iteration again after a bail, so everything
  in them has to be repeatable or logged. A call to a user's routine is neither.
- **Lift the loop into a hidden closure at compile time.** Each variable the loop writes would need a
  cell, which slows down the loops that never get hot, and `return`, `last` and `next` would have to
  cross a routine boundary.

## Risks and how they are checked

- **A write is lost or seen late.** D2 and D3 decide that. `t/control/while-continues-in-spec-tier.t`
  has a case for each row of D2's table and for each exit in D3, and for captured, bound, `our` and
  `state` variables, nested loops and lazy `gather`. rakudo passes it. mutsu passes it with the tier
  on, off and in stress mode, and with `MUTSU_GC_THRESHOLD=1`.
- **A backtrace names another line.** The test compares the line of an exception thrown in the loop
  after it was compiled.
- **A loop gets slower because it stops often.** D4 bounds the cost. The benchmark suite and the
  kernel loops (`bench-fib`, `bench-tak`, `bench-mandelbrot`) showed no difference beyond noise in
  the prototype, but these runs are short, so the CI benchmark decides.
- **A short script pays for a compile that it cannot use.** One compile costs about 0.05 to 0.2
  million instructions. For whole scripts whose loop ends at 300 to 1,000 iterations and stops often,
  that was 0.1% to 0.7% more instructions than with the tier off (20.8 to 28.9 million in all). At 200
  iterations nothing is compiled. The first three loops of the table gain more than 100 ns per
  iteration, so they have paid for the compile after about 500 iterations. The last one gains 18 ns and
  needs a few thousand.
