# `given`/`when` with integer literals no longer looks up `$_` by name

Every `when` clause looked up the `$_` local by its name, a string lookup in
the symbol table, before it smartmatched. It now finds the slot by symbol.
A `when 2` clause on an `Int` topic also compares the two integers directly
instead of going through the general smartmatch. Every other topic (a `Str`,
a `Rat`, an allomorph, a Junction) is matched as before.

Raku++'s `mainwhen` kernel (a three-way `when`/`default` ladder in a loop):
6.9k to 5.8k instructions per iteration (callgrind, release build).
