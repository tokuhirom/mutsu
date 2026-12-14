# A hot C-style `loop (;;)` runs natively, iteration after iteration

ADR-8819 D1 gave `while`/`until` a native loop driver: the condition and the
body compiled together, looping without returning to the interpreter. A
C-style `loop (init; cond; step)` still re-entered its JIT range from the
interpreter on every iteration (`try_enter_range`, `enter_settled_range`,
`run_range_polled`, `finish_native_range`). It now uses the same driver, with
the step compiled after the body. The step is marked in the driver's state,
so an error or a resumed warning from the step is handled as the step's:
`next` still runs the step, `redo` does not, and a resumed warning in the
step finishes that step once (#18034).

Two smaller costs in the same loop are gone too:

- `nqp::getuniprop_int` / `getuniprop_bool` on native operands take a direct
  path instead of the name-keyed text table, and a General_Category value
  code is a table load.
- `!` on a plain `True`/`False` flips it without the general truthiness
  check.

Measured on a release build, per iteration of Red's
`Red::Regex::Unicode::property-ranges` loop (the standalone form in #18034;
callgrind instructions, 20k vs 120k iterations): 6.15k -> 4.60k. The full
0x110000 scan takes 0.47 s (was 0.59 s; rakudo 0.11 s). Most of what is left
is the per-iteration `my int $matches = ...` declaration
(`SetVarTypeScoped`, `TypeCheck`, `SetLocalDecl`, ~2.3k).
