# A nested BEGIN calls the unit's routines and names its composed packages at parse time

A `BEGIN` inside a routine, a block or a package body used to stay in the
BEGIN-time prologue whenever it called one of the program's top-level `sub`s or
named a class the parse had already composed. It now runs when the parser
reaches it, as a top-level `BEGIN` already did (ADR-20414): the routine is
installed ahead of it, and the class is the one the unit adopts. A routine or
type a scope around the `BEGIN` declares under the same name still means that
scope's own, and a unit routine that reads a variable such a scope shadows keeps
the `BEGIN` in the prologue.

So `sub g { 2 }; sub f { BEGIN say g() }; 1 +;` prints `2` before reporting the
syntax error, as on rakudo.

`MUTSU_TRACE=begin` also names why the loader declines a `BEGIN`, and which
statement of a nested scope holds later ones back.
