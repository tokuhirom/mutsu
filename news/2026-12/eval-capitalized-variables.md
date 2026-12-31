# A capitalized variable declared in an `EVAL` stays its own

`my $E = 1; EVAL 'my $E = 3'; say $E` printed 3: a scalar whose name starts
with a capital was mistaken for a type name, so the declaration in the `EVAL`
reached the program's variable. It now prints 1, as with a lowercase name.
