# A parse-time BEGIN may declare and call its own subs

A top-level `BEGIN` of the program that declared a `sub` in its own block and
called it (`BEGIN { sub boom { ... }; boom() }`) waited for the BEGIN-time
prologue, and so did every compile-time effect after it (#20166).

It now runs at parse time. Such a `sub` is lexical to the `BEGIN` block, as
on rakudo: what it registered in the routine registry is taken out again
after the run. So the unit does not see it, and a unit routine of the same
name keeps answering outside the block.
