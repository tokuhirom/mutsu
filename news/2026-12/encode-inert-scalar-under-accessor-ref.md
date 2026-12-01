# A sigilless argument's `.Str` takes the method-site lane

`JSON::Fast`'s encoder calls `str-escape(.key.Str)`, and `str-escape` takes a
sigilless parameter. Binding an argument to a sigilless (or `is rw`) parameter
raises an accessor-ref request, which asks a user accessor for its container
instead of its value. Every fast lane for a method call declined while that
request was pending, so each `.Str` on a plain string walked the full
`CallMethod` path at about 4.4k instructions.

A built-in row of an inert scalar (`Str`, `Int`, `Num`, `Rat`, `FatRat`,
`Complex`, `Bool`) is never an accessor, and the full path only consumes the
request for such a receiver. The scalar-row front, the JIT scalar-row arm and
the method-site lane now answer that receiver too, and consume the request as
the full path does.

The same change makes the compiler temporaries of `with` and of a slot-closed
topicalizer (`__with_tmp_N`, the `given`/`for` topic slot) fresh locals. These
names are never bound by a caller, so a light call no longer looks each one up
in the caller's env by name. `jsonify` has seven of them.

`bench-json-fast-encode+jit` under `scripts/bench-det.sh`, both sides from
release builds of the same main: 309,022,234 → 300,211,922 instructions
(−2.85%). `bench-json-fast-decode+jit` is unaffected.
