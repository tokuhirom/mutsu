# A module's BEGIN in a block or a routine runs at the module's parse

ADR-21056 M1 slice 1 ran a module's top-level and package-body `BEGIN` when
the parser reached it, but a `BEGIN` inside a block or a routine of the module
still waited for the module's prologue, which runs it on every load. That gate
is gone (ADR-21056 §3 step 2): such a `BEGIN` now runs at the module's compile
like the program's nested one, and its replay -- the values it left in the
module's variables -- is lifted into the module's prologue. A load from the
precompilation cache replays those values and runs no `BEGIN` code, as on
rakudo:

```raku
unit module M;                           # lib/M.rakumod
my @l;
sub f is export { { BEGIN { note "begin"; @l = 1, 2, 3 } }; @l.elems }
```

`use M; say f` prints `begin` only on the run that compiles `M`. A `BEGIN`
whose effect the cache would not replay (a stash binding) still waits for the
prologue, until the cache entry records that state (ADR-21056 §3 step 3).
