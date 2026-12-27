# Exit phasers in expressions, names of anonymous methods

- `say (my $v will leave { ... } = 5)` runs the phaser when the block around it
  exits, and the declaration answers its variable. So do `will keep`,
  `will undo` and a `LEAVE { }`, `KEEP { }` or `UNDO { }` written as a term.
- `anon method m { }` knows its name: `.name`, `&?ROUTINE.name`, backtraces and
  `.AST` show it, and `callsame` finds the next method by it.
- `@a[(*, 1)]` answers all elements for the `*` in the list, not `Any`.
- A call that hands a class of the program without parents to a parameter of
  another type (`class C { }; sub g(Int $x) { }; g(C)`) is refuted at compile
  time.
