# `.so`/`.not` ask a declared `Bool` through a method-table row

`.so` and `.not` of an object whose class declares its own `Bool` answer by
that `Bool`, as Rakudo's `Mu.so` does. The VM decided this in two by-name
gates ahead of the method table; two preemptive `Mu` rows decide it now, for
every call route, and an error the `Bool` raises propagates (ADR-11276
§9.249).
