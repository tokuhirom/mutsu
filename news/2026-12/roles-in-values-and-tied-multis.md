# Roles mixed into values match, and tied multis are an error

A role that a value got at run time, an anonymous one included, now matches the
value with `~~` and `.does`. `H[2]` and `H["2"]` are two types with two puns,
`.^mro(:roles)` and `.WALK(:roles)` list the roles in Rakudo's merge order, and
a call of `.are`, `.^add_attribute` or a metamethod on a plain value answers as
Rakudo does.

Two `multi` candidates of the program that tie now raise
`X::Multi::Ambiguous` also when a builtin has their name. mutsu used to call
the builtin instead.
