# `nqp::push_s` onto a captured `str` array clones no array handle

JSON::Fast's encoder builds its output in a `my str @out` declared by
`to-json` and appended to by the nested `jsonify` and `pretty-*` subs:
`nqp::push_s(@out, '"')`, `nqp::push_s(@out, $comma)` and the like, three or
more per encoded value. Each append compiled to `GetLexFree{@out}`, the
string's `LoadConst` or `GetLexFree`, and `NqpOp{push_s}`: the first op cloned
the array handle out of the slot's cell onto the stack, and the append dropped
it again, two reference-count round trips of a GC node per string, plus two
more dispatches.

The `GetLexFree` arm now recognizes that run and appends through the array
the slot's cell holds, borrowed under the cell's own lock, when every op would
take its own fast path: both reads served from their filled slots, a `Str`
value, and a plain `array[str]` list store. It applies the `NqpOp` arm's other
effects in the same order and pushes the string as the op's result; anything
else declines before touching any state. The JIT compiles the same run to one
shim that answers it or runs the `GetLexFree` alone, and branches past the run
when it was answered, as it does for a borrowed method call; its one-op `step`
shims never look ahead.

`bench-json-fast-encode` with the JIT on (profiling build, `BENCH_DET=1`,
warm, one workload measured as the difference between a one- and a
three-workload run, on top of the `nqp::istype` branch fusion): 233.3M to
226.8M instructions per workload, -2.8%. About 15,600 appends per workload
take the new path (#8673).
