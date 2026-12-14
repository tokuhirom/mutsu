# A hot `while` loop runs its condition and body natively, and a comparison condition is tested from its word

A `while` / `until` loop ran its condition range and its body range through `run_range` once each
per iteration. Each call paid the JIT range-entry path again (`try_enter_range`,
`enter_settled_range`, `run_range_polled`, `finish_native_range`): about 400 instructions per
iteration before the loop did any work.

ADR-8819 D1 adds a native driver for condition loops, extending the int-range `for` driver of
#19537. When the loop is hot and needs nothing per iteration from the interpreter loop, its
condition and body compile into one native function. The function tests the condition
(`while_test`: the same Failure marking and truthiness as the interpreter loop), runs the body, ends
the iteration at the back-edge (`while_advance`: the stack base, pending DESTROYs) and loops.

The driver declines a loop that collects its values, isolates `$_`, declares `state` variables or
releases body slots for DESTROY. It also hands back to the interpreter loop for:

- a gather suspension, a halt, and the iteration-256 loop-kernel retry, which the interpreter
  loop handles at the top of the next iteration;
- every control signal and exception (`next`, `last`, `redo`, labels, `die`, a resumable
  warning). The driver records whether it came from the condition or the body, so the
  interpreter loop handles it exactly as it handles an interpreted iteration's outcome.

ADR-8819 D2 makes the loop test itself cheaper. A condition that leaves a plain `True` or `False`,
as every comparison op does, can be neither a Failure nor an object with a user `Bool` method, so
`pop_loop_condition` answers it from the value's word alone. Only other values take the generic
test. This applies to `while` / `until`, `loop (;;)` and `repeat`, with the JIT on or off.

On a reference loop that a kernel declines (`while $i < $n { $i = $i + 1; $x = $x.succ }`, release,
4-core container), the time per iteration went from 118 ns to 89 ns with D1. Callgrind shows
~1,970 → ~1,500 instructions per iteration with D1, and ~1,330 with D1 and D2 together. `t/control/while-loop-jit-driver.t` covers each of the exits
above on loops that run past the JIT threshold.
