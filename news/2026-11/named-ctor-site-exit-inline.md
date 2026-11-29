# The Pair-free construction site's exit tests its pending state inline

After the construction lane answers `Class.new(k => v, ...)` without Pairs
(#19568), the call site clears the state a call leaves pending -- argument
sources, rw writebacks, caller-variable writebacks, local updates -- as the
site cache's kernel lane does. Each of those was an out-of-line call that
found its list empty, since a construction runs no user code. The tests are
now inline, so the common case makes no calls, and the receiver check probes
the `Package` tag before decoding the value.

Callgrind, `BENCH_DET=1`, profiling build, against `main` at 7d239b3e:
`bench-class` 165,600,270 -> 165,219,930 instructions (-0.23%, ~42 per
`Dog.new`). Of the ~315 instructions the site spends around the lane per
construction, the rest is the arguments' drop, the op decode and the stack
hand-off, which the call needs.
