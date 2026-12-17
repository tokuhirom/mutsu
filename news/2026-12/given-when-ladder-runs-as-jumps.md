# A simple `given`/`when` ladder runs as jumps

ADR-22515, first stage. A `given` whose body is a `when`/`default` ladder is now compiled like a
`when`-free `given`: a `GivenEnter`/`GivenLeave` pair around the body, with the topic in a frame
slot. Each `when` becomes a `WhenTest` of its literal matcher and a jump past the clause. A matched
clause leaves its value and jumps to the end. There is no succeed signal, no nested range per
clause and no `$_` binding in the env, and the loop around the ladder stays in the JIT.

This stage takes a ladder whose matchers are literals, whose last clause is a `default`, and whose
clause bodies call no user code. Such a ladder cannot meet a `succeed` or `proceed` that it did
not write itself, and the scan refuses those. Every other `given` keeps the compound op.
`MUTSU_GIVEN_FLATTEN=off` turns the flattening off.

Raku++'s `mainwhen` kernel (a three-way ladder in a 200,000-iteration loop) went from about 80 ms
to 42 ms, and from 5.8k to 2.7k instructions per iteration (callgrind, release build).
