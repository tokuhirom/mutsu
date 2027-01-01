# A module's `our` variables and the program's variables of the same names

- A routine of a module that stores to the module's `our @n` or `our %n`, or
  that hands them to a closure, no longer writes the program's `@n` when a
  closure of the program changes that one (#26062). `push`, element stores,
  `temp`, `let`, `gather`, `start` and nested subs are all covered.
- A sub of the program that a module's `.map` closure calls no longer stores
  to the module's variable of the same name.
- The routine's view of the module's variables is taken down before the
  program's scope comes back, so a store to the program's `our %h` after such
  a call is no longer lost.
