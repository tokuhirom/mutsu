# A candidate of a `multi` is one clone

The `state` variables and the `once` of a `multi sub` declared in a routine, a
block or a method go on when that code runs again, as in Rakudo: the candidate
is one clone for the whole program. They used to belong to whatever called it,
so the count started again when a sub inside a closure made the call, and a
`once` ran for each call of the routine around it. A plain `sub` still starts
afresh for each run of the code that declares it.

Three more answers no longer depend on which call path runs the code:

- A raw parameter given a `$_` that the block of a `.map` assigned
  (`@a.map({ $_ = 3; f($_) })`) is the element, also for a method or a code
  object, and for what the callee binds to it.
- `* += 1` given `$_` (`my &inc = * += 1; for @a { inc($_) }`) changes the
  element, as a pointy block with an `is raw` parameter does.
- What a block answers knows the name of its variable
  (`{ my $y = $_; …; $y }` and `.VAR.name`).
