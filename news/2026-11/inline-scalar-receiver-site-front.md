# A 0-arg built-in method on a method's result is answered at the front of its call site

`$dog.bark().chars` and `$a.describe().chars` call `.chars` on a value the
receiver expression just produced, so they compile to the plain `CallMethod`
rather than `CallMethodMut`. The front that answers `$s.chars` on a variable
from the site's memoized method-table row (`vm_scalar_row_front`) only knew
`CallMethodMut`. The plain call went through the method-site inline cache's
arming, the inline-receiver admission checks and the method-site lane's whole
guard before reaching the same row: about 1,200 instructions per call.

The front now also answers a zero-argument `CallMethod` on a `Str`, `Int`,
`Num`, `Rat`, `FatRat`, `Complex` or `Bool` receiver, before the inline
cache, behind the same per-call guard and only from a memo the lane filled
under the current registry write generation. The plain call's full path
differs by name (`.perl`, `.throw`, ...), which the site's static verdict
already excludes for an inline receiver, and by retyping a native array's
answer, which a scalar receiver never is.

A `.chars` on a method result now costs about 830 instructions through the
JIT's call helper. `bench-class` under `BENCH_DET` callgrind went from 149.35M
to 145.61M instructions (-2.5%). This is part of the `bench-class` work in
#19537.
