# Type names find the type that is in scope

Several ways of naming a type picked the wrong one of two types with the same
name, or kept a name alive too long. All of them now answer as Rakudo does:

- `A::B` with a `my class A` in scope starts at that `A`, not at the package
  `A` of the program.
- `does GLOBAL::Q` and `is GLOBAL::Q` behind a `my role Q` compose the package
  role.
- A `my class`, `my enum` or `my subset` in the last inner block of a
  `do { { … } }` ends with that block.
- `require Foo` in a routine of a module declares `Foo` in that routine only;
  the program and the module's other routines do not see it.
- `$?MODULE`, `$?CLASS` and `$?ROLE` outside of a module, class or role are
  refused when the program is compiled (X::Undeclared).
