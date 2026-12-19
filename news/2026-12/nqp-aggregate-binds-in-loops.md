# `$t := @a` inside a loop no longer re-runs the whole bind store

A rebind of a scalar to an array or hash variable inside a loop
(`nqp::while(..., ($last := @values))`, as `::Fast`-style module code
writes it) went through the general bind store on every iteration: about
13,000 instructions to resolve both names through the env, the alias tables
and the readonly registry, only to write back what the previous iteration
had left (ADR-9291 K0, the array half).

The compiler now fuses the bind into one `BindLocalAggregate` op. When an
earlier run of the same bind already left both slots, the readonly verdict
and the alias key as the general store would, the op does nothing (debug
builds run the general store anyway and assert that it changed nothing).
Inside a loop kernel (ADR-9291 D7) the bind runs once per kernel run, at
its place in the first iteration that reaches it, when the region uses
neither slot elsewhere, binds each target once and makes no call.

The `rebind` part of `benchmarks/bench-nqp-hot-paths.raku` went from
19.4 ms to 0.023 ms (rakudo: 0.042 ms); its loop is 23 instructions per
iteration, down from 13,324.
