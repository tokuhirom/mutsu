# A BEGIN with a block or reading $*REPO runs at parse time

A top-level `BEGIN` of the program runs when the parser reaches it (ADR-17558
slice 5). Before this change, two more shapes still waited for the BEGIN-time
prologue (#20166):

- A `BEGIN` that made a closure while it touched a unit variable, such as
  `my $s; BEGIN $s = (1,2).map({ .Str }).join(" ")` or `... .map(*.Str)`. A
  closure made over the parse-time copy of `$s` would have kept the copy. A
  closure that captures no unit variable keeps nothing of the unit, so it no
  longer refuses. A block's implicit topic counts as its own: it falls back
  to the unit's `$_`, which is in the same static state at parse time as in
  the prologue.
- A `BEGIN` that read `$*REPO`. Until the parse meets a `use lib` of the
  unit, the chain is the one the unit starts with, at parse time as in the
  prologue.

These are slices 1 and 2 of ADR-20166 (Proposed). Its later slices give the
unit's variables and routines a parse-time pad, for a closure over a unit
variable and a `BEGIN` that calls the unit's own routine.
