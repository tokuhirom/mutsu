# `.VAR` of an `@`/`%` name bound to a List, Range or Map is that object

`sub r(@c) { @c.VAR.^name }; r((1,))` gave `Array`, and so did
`my @t := (1, 2)` and `my @s := 1..3` (and `Hash` for a Map-bound `%m`).
In rakudo such a name has no Array/Hash container of its own, so `.VAR` is
the bound object: `List`, `Range`, `Map`. `.VAR` now returns it (#22906).
