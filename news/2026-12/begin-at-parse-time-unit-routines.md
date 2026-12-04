# A parse-time BEGIN can call the program's own routines

`sub g { 1 }; BEGIN say g()` used to keep its `BEGIN` in the BEGIN-time
prologue: the unit's routine did not exist while the parse ran. Every
compile-time effect after it, a `use` included, then waited too (ADR-17558
§7.1).

ADR-20166 slice 4 (#20166) installs the program's own top-level routines
that such a `BEGIN` calls before running it, transitively: a routine calling
another unit routine, and a recursive one. rakudo has installed each by the
time its parser goes on. The unit adopts the installed routines (the parse
install already used for `use M &name`). Their unit variables are unit-pad
containers (slice 3), so a routine over `my $v` sees `$v` in its static state
at BEGIN time and every later write at run time, as on rakudo.

A routine with traits, a `multi`, an operator or one with a computed name
still keeps the `BEGIN` in the prologue.
