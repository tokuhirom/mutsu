# Names rakudo refuses at compile time: `O` of another scope, `augment` without the pragma

- `module M { sub O { 3 } }; say O` printed `O`. A capitalised name that only a
  routine of some other scope has is "Undeclared routine" now, as a lowercase
  one was, also in an `EVAL` (#24254).
- `augment class Int { }` without `use MONKEY-TYPING` is refused when the
  program is compiled, with the place in the source. Before, everything ahead
  of the statement ran first, and in a routine that nobody called it was never
  refused (#25235).
- "Did you mean" also offers the constants, sigilless variables, enum keys and
  types of the unit's top level: `constant alpha = 1; say alphb`.
- `N::f` without parentheses calls the `our sub f` of a package that an `EVAL`
  declared; only `N::f()` did.
