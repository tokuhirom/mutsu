# A module's top-level BEGIN runs at the module's parse

ADR-21056 M1, slice 1. A `BEGIN` at a module's top level, or in its `unit`
package body, used to wait for the module's BEGIN-time prologue, which runs on
every load. It now runs when the parser reaches it, as the program's own
`BEGIN`s already do (ADR-17558 slice 5, ADR-20414). The values it leaves in
the module's variables become their static values, so a load from the
precompilation cache replays them and runs no `BEGIN` code, as on rakudo:

```raku
unit module MB;                  # lib/MB.rakumod
my $x;
BEGIN { note "MB begin"; $x = 42 }
sub get-x is export { $x }
```

`use MB; say get-x` now prints `MB begin` only on the run that compiles the
module, and `42` on every run.

The program's checks that a `BEGIN` reaches only what its unit has declared
now ask whether the parse is the unit's own (`is_unit_own_parse`: the program
or a module). A module's `BEGIN` inside a block or a routine still waits for
the prologue; it is the next slice. State the cache cannot hold yet (a
closure) makes every load compile the module, so such a `BEGIN` still runs on
each load.
