# `@a.elems` on a local answers from the slot

A zero-argument built-in method called on a plain `@`/`%` local (`@a.elems`,
`%h.keys`, `@a.end`) read the receiver onto the stack. It then went through
every layer of the method call site before the method-site lane answered
from its remembered row. The `GetLocal` + `CallMethodMut` pair is already a
borrowable call shape, so an `Array`/`Hash` receiver in it is now answered
from the slot. That answer uses the lane's own memo entry for the receiver
shape under the current registry generation and asks the lane's per-call
guards. Only a pure row takes this path. Anything else, and any error or
warning, runs the call as before. A `$t = @a.elems` loop costs 1,985 instead
of 2,963 instructions per iteration (3,363 instead of 4,438 with the JIT
off; callgrind slope, profiling build).
