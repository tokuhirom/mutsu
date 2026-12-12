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

A load from the precompilation cache replays the values such a `BEGIN` left
and runs none of its code, as on rakudo: `note "MB begin"` in a module's
`BEGIN` prints only on the run that compiles the module.

Two parts wait for later slices. A module's `BEGIN` inside a block or a
routine still waits for the prologue. And so does one whose effects a cache
hit would not replay: anything beyond assignments to plain variables, output
and expressions of literals, variables and operators (a stash binding such as
`OUR::<&f> := ...`, a method or routine call), which
`module_begin_effects.rs` checks. Recording such state in the cache entry
(ADR-21056 §3 step 3) lets those run at the parse too.
