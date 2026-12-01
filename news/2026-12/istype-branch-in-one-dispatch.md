# `if nqp::istype(..., Type)` tests and branches in one dispatch

`if nqp::istype($x, Type)` compiles to the read of `$x`, an `NqpIsTypeC`
site that replaces the value with a 0/1 answer from its inline cache, and a
`JumpIfFalse` that pops the answer and branches. The jump was a dispatch of
its own, with the guards of a general truthiness test around a value that can
only be 0 or 1. JSON::Fast's `jsonify` runs a chain of up to thirteen such
tests for every value it encodes, about 32,000 per `bench-json-fast-encode`
workload.

The `NqpIsTypeC` arm now looks at the op after it. When it is a
`JumpIfFalse` and the site's cache answers for the value's built-in kind, the
arm pops the value and takes the branch itself, so the answer never goes
through the VM stack and the jump is not dispatched. Anything else -- a cache
miss, a Proxy, the per-op trace, opcode histogram or profiler switched on --
declines before changing any state, and the two ops run one at a time as
before. The JIT's `step` and `step_run` shims run one op per call and continue
with the next op themselves, so they enter through `exec_one_single`, where
the arm never looks ahead.

A first version looked ahead from the `GetLocal` before the site as well,
and answered all three ops. It saved more on this benchmark, but the
look-ahead in the interpreter's most frequent op cost every other program
1.5-4% with the JIT off (bench-det), so the look-ahead starts at the site.
