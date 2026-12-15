# A borrowed method call in JIT code takes the site arm's direct path

`$t = $o.m()` in a JIT-compiled loop is a borrowed call (ADR-19599 D1): the
receiver stays in its slot and is lent to the method kernel, with no clone
and drop. But the borrowed call found its kernel through the site table on
every iteration: a hash probe, a clone of the entry's action, the
process-wide gates, the plan's currency and the kernel lane's per-call
checks. The JIT's site arm (ADR-19537) already had a direct path that answers
the same entry from a compile-time snapshot and folds the process-wide gates
into the spec gate epoch, but it ran on the operand stack, so the borrowed
call never used it.

Now the receiver's `GetLocal` of a borrowable call whose site has a kernel
arm calls a shim that tries the arm's direct path on the borrowed operands
first (`vm_jit_borrowed_arm`), then the borrowed call, then the `GetLocal`
itself.

The JIT also fuses a statement `$i++;` (or `--`, prefix or postfix) on a
proven Int local with the `SinkPop` after it: the slot is stepped and nothing
is pushed, where before the old value was pushed and then popped by a
generic `step`.

On #8880's `method_call` row (`$t = $o.m()` in a `while` loop, callgrind,
profiling build, slope over 20,000 to 220,000 iterations) a loop iteration
went from 2,042 to 1,504 instructions (-26%).
