# A user variable trait runs when the parser finishes its declaration

A `trait_mod:<is>(Variable ...)` handler now runs while the parser reads the
declaration, as rakudo applies the trait while the declaring block compiles
(ADR-20414, #20166). The handler sees the state the `BEGIN`s ahead of the
declaration left, and a `BEGIN` after the declaration sees what the handler did.
This holds at the unit's top level and in nested blocks. Before, the BEGIN-time
prologue applied the trait, and every later `BEGIN` of the unit had to wait in
the prologue too.

The parser and the prologue build the lifted trait application with the same
helpers, which now live in `src/var_trait_lift.rs`. A declaration the loader
does not take keeps its traits for the prologue. That covers a routine's body,
a package body and a fragment parse.

Two related fixes came with it:

- A handler's `$v.var = 'x'` on an `@` or `%` variable assigns to it the way
  `@a = 'x'` does, so the variable holds `["x"]`. Before, the variable was bound
  to the bare value.
- A nested block's variable starts each entry from the value the handler set.
  `for 1..2 { my $y is t; ...; $y = 7 }` now gives `[42 42]`. Before, the
  second entry saw the first entry's `7`.
