# The traits of a lexical type run in order with the `BEGIN`s of its block

`{ my class A is seen { }; BEGIN say "b" }` ran the `trait_mod:<is>` handler
when the block was entered, after the `BEGIN`. It now runs where the
declaration is compiled, as in Rakudo, for a class, role, subset, enum or
grammar, and also when the code around the declaration never runs. It runs once
however often the block is entered. A `BEGIN` that calls a routine of the
program no longer waits for the block when the block declares such a type
(#23411).

A method that a trait or `.^add_method` gives to a role now reaches the classes
that do the role.
