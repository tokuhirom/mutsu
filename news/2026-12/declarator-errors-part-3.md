# Errors about misspelled declarations

- `class -1 { }`, `class [1] { }`, `class (1) { }`, `enum -1`, `sub -1`,
  `token t;` and `token (1);` are refused with rakudo's message, at the place
  where the name or the body should be.
- An `is` without a name is "Invalid name", a `does` without one "Malformed
  trait": for types, routines, parameters, variables, attributes, constants
  and enums.
- `class A { }; class B;` says that it is too late for a unit-scoped class,
  also after an anonymous class, and `my $c = class { }; unit class B;` is
  refused.
- `unit class A` at the end of the file, without the `;`, is refused.
