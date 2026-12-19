# Loop kernels keep `$x := nqp::create(C)` as attribute values

A loop body that creates an object with `nqp::create` each iteration and
only reaches it through `nqp::bindattr*`, `nqp::getattr_i` / `_n` and
`nqp::istype`, as nqp-heavy modules (the `::Fast` family) build their
iterator and result objects, now runs in a loop kernel without building the
object at all.

- **Lanes, not objects.** Each attribute the body binds becomes a machine
  `Int` or `Num`. A bind writes it and a read after the bind reads it;
  `istype` is answered once at entry for the class.
- **The variable afterwards.** The generic path leaves `$x` holding the last
  iteration's object. The kernel builds that one object when the loop ends,
  or when it bails: `nqp::create` of the class, then the body's own bind
  sites run on it, then the `:=` store. A bail keeps the lanes as the bailed
  iteration found them, so the generic rerun sees exactly the generic state.
- **What the kernel declines.** A create that is conditional or not the first
  use of `$x` in the iteration, a read of an attribute before its bind, a
  conditional or repeated bind, any other use of `$x` (a method call, an
  array push), a class with a `DESTROY` anywhere, and a class that does not
  create by its representation (a native array, a `Map`, ...).

The `objects` part of `benchmarks/bench-nqp-hot-paths.raku` went from about
18,400 to 83 instructions per iteration (callgrind, release build); 20,000
iterations now take 0.55 ms, against 1.05 ms on rakudo. This is stage K3 of
ADR-9291 Amendment 1.
