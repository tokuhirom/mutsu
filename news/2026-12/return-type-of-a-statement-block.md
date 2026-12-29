# The return type of a statement's pointy block is checked

`do for 1..3 -> $x --> Str { $x }` ignored the `--> Str`. The block of `for`, `if`, `with`,
`given`, `while` and `until` now keeps its return type as a routine does:

- a value of another type is refused with `X::TypeCheck::Return`;
- `--> Str()` coerces each value, and `--> Nil` or `--> 7` gives that value;
- a type that does not exist is refused, also when the loop never runs.
