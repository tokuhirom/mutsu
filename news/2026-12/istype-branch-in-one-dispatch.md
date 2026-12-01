# `if nqp::istype($local, Type)` branches in one dispatch

`if nqp::istype($x, Type)` compiles to three ops: `GetLocal` pushes the local,
the `NqpIsTypeC` site replaces it with a 0/1 answer from its inline cache, and
`JumpIfFalse` pops that and branches. Each was a full dispatch with its own
guards, so one test cost about 640 instructions even when the site's cache
already knew the answer. JSON::Fast's `jsonify` runs a chain of up to thirteen
such tests for every value it encodes, about 32,000 per
`bench-json-fast-encode` workload.

The `GetLocal` arm now looks at the two ops after it. When they are
`NqpIsTypeC; JumpIfFalse`, the local is read through `GetLocal`'s fast path,
and the site's cache holds the answer for the value's built-in kind, it takes
the branch directly: no value or answer goes through the VM stack and the
other two ops are not dispatched. Anything else -- a cache miss, a Proxy, a
`HashEntryRef` behind a cell, the per-op trace or opcode histogram switched on
-- declines before changing any state, and the three ops run one at a time as
before. A test that fills the cache still runs unfused once. The JIT's
`step` and `step_run` shims run one op per call and continue with the next
op themselves, so they enter through `exec_one_single`, where `GetLocal`
never looks ahead.

`bench-json-fast-encode` with the JIT on (profiling build, `BENCH_DET=1`,
warm, one workload measured as the difference between a one- and a
three-workload run): 242.0M to 233.3M instructions per workload, -3.6%. Every
one of the 95,580 site executions in the three-workload run took the fused
branch (#8673).
