# A method that returns a numeric constant is inlined in a loop kernel

`$t = $o.m()` with `method m() { 1 }` in a `while` loop, the `method_call` row of
`benchmarks/micro/primitive-ops.py` (#14633), went from 1,544 to 24 instructions per iteration
(callgrind slope, profiling build). The empty loop is 12.

A loop kernel (ADR-22416 D4) inlines a call only when the method's kernel runs on the numeric
lane. That lane required a numeric operator last, so a body that is a single `Int` or `Num`
constant was not numeric, and the whole loop fell back to the JIT body with a full method call
per iteration. A one-constant kernel has no read to check, and its value is the constant on
either lane, so it now counts as numeric. Guards are those of every inlined call: the receiver's
class, the method table and spec-gate generations, and wraps.
