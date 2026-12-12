# A module's top-level BEGIN runs at the module's parse

ADR-21056 M1, slice 1. A `BEGIN` at a module's top level, or in its `unit`
package body, used to wait for the module's BEGIN-time prologue. It now runs
when the parser reaches it, as the program's own `BEGIN`s already do
(ADR-17558 slice 5, ADR-20414). It is no longer a prologue effect, so a `use`
after it in the module loads at parse time too, in source order, instead of in
the prologue. The values it leaves in the module's variables become their
static values.

The program's checks that a `BEGIN` reaches only what its unit has declared
now ask whether the parse is the unit's own (`is_unit_own_parse`: the program
or a module). A module may compile inside a running frame (a run-time
`require`), so its `BEGIN` runs as a nested run.

Two parts wait for later slices. A module's `BEGIN` inside a block or a
routine still waits for the prologue. And a module whose `BEGIN` ran at its
parse is not cached yet, since what the `BEGIN` did outside the module's
variables (a stash binding such as `OUR::<&f> := ...`) is in no cached tree.
Every load compiles such a module, so its `BEGIN` still runs on each load, as
before. Recording that state in the cache entry (ADR-21056 §3 step 3) brings
the run count down to rakudo's single run.
