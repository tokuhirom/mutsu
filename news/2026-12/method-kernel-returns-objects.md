# A method that returns `self` or an object attribute runs as a kernel

`method parent { $!parent }` and `method me { self }` never ran as method
kernels (ADR-19537 D3): a kernel computed only on `Int`, `Num`, `Str`,
`Bool` and undefined built-in values, so an object read made it bail and the
call took the slot frame. A kernel value can now be a plain object that is
only passed through to the result: every operator, truth test and
`.defined` still bails on it, because its class may declare `Bool`,
`defined` or a coercion. `self` alone in a body is a kernel op. A
`$t = $o.m()` loop costs 2,061 instead of 6,960 instructions per iteration
for `$!p`, and 1,942 instead of 6,080 for `self` (callgrind slope, profiling
build).
