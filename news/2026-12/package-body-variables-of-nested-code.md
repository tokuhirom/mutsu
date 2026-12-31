# Code nested in a package reads the variables around it

`my $z = 9; module M { my $z = 4; module N { our sub f { $z } } }; say M::N::f`
printed `9`: the run time looks a routine's free variable up under the package
the routine runs in, `N`, and then in the caller's scope, but the variable is
that of `M`'s body. Which package declares a variable, and whether a nearer
scope has the name too, is known where the code is compiled. The compiler now
records it (`CompiledCode::package_homes`), for routines, closures, parameter
defaults, attribute initializers, classes, `EVAL`, and packages written in a
closure or in a block of a package body.

Fixed along the way:

- edits through the name (`$z.push(3)`, `$z ~~ s/4/6/`, `cas $z, 4, 8`,
  `$z⚛++`, `@z = 6`) of a package routine reached the caller's variable of the
  name;
- a module declared in a routine, or by an `EVAL` in one, read the routine's
  variable of a name that its own body declares;
- a class declared by an `EVAL` in a package, and constants of the same name in
  neighbouring blocks (#25789);
- a closure over a variable that a loop's condition declares (#25791).

A parameter of a `for` loop in a package body (`module M { my $z; for 1, 2 -> $z
{ module N { … } } }`) hides the body's variable for the code nested in the loop
too. An `EVAL`ed package that declares a variable named as the read-only
parameter of the loop or the routine around the `EVAL` can assign to it, and
`OP=` on a constant is refused as `=` is ("Cannot assign to an immutable value").

A `gather`, an EVAL, `s///`, an `is rw` argument and `temp` in a routine of a
block that stands in a package body mean the variable of that block, and an
`our` variable stays readable beside a block of another class with a variable
of the name.
