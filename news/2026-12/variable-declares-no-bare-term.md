# A forgotten sigil is an error before the program runs

`my $c = 5; say c` printed `c`: a bare word of one letter fell back to its own
name where a variable of that name was in scope, a longer name died only when
the statement ran, and in an `EVAL` the bare word read the variable. A variable
declares no term, so each is now rakudo's `Undeclared routine: c used at line 1.
Did you mean '$c'?`, raised before any of the program runs.

The same goes for a `constant $c`, and for the name of a method or token of a
class, which is no routine outside it.

`foo = 6` beside a `$foo` assigned to the variable; it is now refused with
rakudo's "Preceding context expects a term, but found infix = instead."
