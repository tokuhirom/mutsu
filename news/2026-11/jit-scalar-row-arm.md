# JIT code calls a scalar method row's handler directly

`$d.bark().chars` and `$s.chars` in JIT code went through the generic
call-method helper. It re-entered the call site, and the site's scalar-row
front (`vm_scalar_row_front`) did the following on every call before reaching
the method-table row's handler:

- decoded the opcode and read the site's static verdict;
- took the receiver's shape;
- locked the site memo, compared its generation and looked the row up;
- re-checked the shape;
- HLL-ized the answer.

When the JIT compiles such a site and the memo already holds a pure row for a
`Str`, `Int`, `Num`, `Rat`, `FatRat`, `Complex` or `Bool` receiver, it now
builds a scalar-row arm (`vm_jit_scalar_row_arm`). The arm is a leaked
snapshot of the receiver shape, the row's handler and the registry write
generation the memo held it under. A call through the arm checks the
receiver's shape, the generation and the front's own per-call guard, then
calls the handler directly. A built-in scalar answer skips HLL-izing, since
HLL-izing would leave it unchanged.

Any other case runs the generic path from the unchanged stack, so a stale arm
is never wrong, only slower. That covers another shape, a moved generation,
a warning or an error answer, a pending writeback and a wrap that may reach
the receiver.

`bench-class` under `BENCH_DET` callgrind went from 142.27M to 137.84M
instructions (-3.1%). A `$c += $d.bark().chars` loop costs 323 fewer
instructions per iteration. This is part of the `bench-class` work in #19537.
