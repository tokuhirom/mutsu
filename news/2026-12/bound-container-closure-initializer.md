# A closure in the initializer of `my @a := …` sees what `@a` is bound to

`my @a := (7, { @a[0] })` made an empty array first, and the block kept that one.
The bind now reaches the variable the closure captured, for `@` and `%`
variables, `our` ones and declarations in an expression (#23615). `my ($a, $b) := (1, { $a })` and `my (Int $a, $b) = 1, { $a }` declare
their variables before the right-hand side runs, as the untyped `=` form did.

A coercion type such as `Str()` or `Bool(Mu)` names the type its own scope sees.
A caller's `my class Bool { }` used to replace it, which broke every `ok` of
`Test` called beside such a class (#23595).
