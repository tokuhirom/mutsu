# A BEGIN after a `multi` or `proto` runs at parse time

Every `multi` and `proto` declaration of the program used to be a
BEGIN-time prologue effect. Every later `BEGIN` of the unit then waited for
the prologue, even one that never touched the candidate.

A closed `BEGIN` reaches a unit candidate only by its name, and naming a
routine the unit declares already keeps that `BEGIN` in the prologue. So
under ADR-20414 only an operator's `multi` or `proto` (`infix:<+>` and the
like), which the body reaches without naming it, still counts as an effect.
A `BEGIN` after any other candidate runs when the parser reaches it.

```raku
multi sub f(Int) { 1 }
BEGIN say "early";   # at parse time now
```

`MUTSU_TRACE=begin` now also names these declaration effects, along with a
role the parse did not compose and an effect in a nested scope. ADR-20166's
measurement reads that trace.
