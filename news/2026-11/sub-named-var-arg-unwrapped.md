# `f(x => $i)` stops allocating a `VarRef` for its named argument

A sub call's literal named arguments already travel out-of-band
(`CallFuncNamed`): the value is on the stack and `(position, key)` is in the
site's `NamedArgsSpec`. A variable value still ended in a `WrapVarRef` op,
which allocated a `VarRef` naming the variable -- the provenance a binder
needs to hand an `is rw`/`is raw` parameter, a `*%h` slurpy or a `|c` capture
the variable's container. The light named-call path, which binds plain
parameters only, unwrapped it straight away and dropped it.

The compiler now moves that trailing `WrapVarRef` into the spec entry
(`NamedArgEntry::wrap`), and the op runs only on the route that builds the
Pairs (`materialize_named_args`), in the caller's frame, exactly as it would
have run at the argument. The light path binds the bare value. A non-Pair
literal value also loses its `ContainerizePair`, which only ever rewrites a
Pair.

Callgrind, `BENCH_DET=1`, against `main` at 1e096916:
`f(x => $i, y => 2, z => 3)` x 40,000 went from 335,013,203 to 289,088,360
instructions (-13.7%, ~1.15k per call). `method-call`, `bench-class` and
`bench-ctor` are unchanged (within 0.1%).

Two existing bugs turned up while testing the container routes, both on
`main` too: a named argument does not see a later argument's write to its
variable (#19522), and a `|c` capture write after an `is raw` named bind is
lost (#19530).
