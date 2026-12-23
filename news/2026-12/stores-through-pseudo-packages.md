# Stores through `CALLER::`, `CALLERS::`, `OUTER::` and `UNIT::` reach the variable

`CALLERS::<$x> = 5`, `CALLER::<@a> = 1, 2`, `@CALLER::a.push(3)`, `OUTER::<$x>++` and the other spellings of a variable in a named scope now store into that variable, checked against its type; many of them were lost. Using a dynamic variable before its own declaration in the same scope (`$*t = 5; my $*t = 7`) is the compile-time error Rakudo reports, `my $x, my $y` is a list as an expression, and `$x["a"] = 1` fails instead of turning `$x` into a Hash.
