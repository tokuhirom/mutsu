# A method assigns the class's own `our` variable, and a role's `.map` leaves it alone

Three mix-ups between variables of one name are gone.

- A method of a class in a module file that declares `our @v` assigned the variable of the file when
  that had an `@v` too: `method set { @v = 1, 2 }` changed the file's, and the class kept its old
  value. The declaration `our @v = ...` itself stored there as well (#26156).
- The block of a `.map` or `.grep` in a role's method could change the `our` variable of the class
  that takes the role, instead of the one the role was written under. It took a `module` further
  down that reads the same variable, or a thread that had run (#26157).
- The body or a method of a class that assigned its own `my @v` or `my %v` also replaced the file's
  `our @v` in the package stash (`@GLOBAL::v`). In a module without `unit` the routines of the file
  then read the class's array.
