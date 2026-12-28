# A role does not see the attributes of a role it does

`role P { has $!a }; role R does P { method m { $!a } }` is refused before the
program runs, as in Rakudo: the attributes of `P` are composed into the class
that does `R`, not into `R`. The same use in the default of an attribute of `R`
answered `Nil` silently. The error for an undeclared attribute also points into
the type that lacks it when several types stand on one line.
