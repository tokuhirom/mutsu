# Compile-time parameter types read a loaded module's real exports

A routine's parameter types are checked when the unit is compiled, against the
names its `use`s import. mutsu used to predict those names from each module's
source text, by scanning it for `class`, `role`, `enum`, `subset` and
`constant` declarations.

Two things went wrong:

- A symbol the module binds into `EXPORT::DEFAULT` from code
  (`OUR::<Widget> := Int` in a `BEGIN`) was not in the source scan. So
  `sub f(Widget $w)` died with `Invalid typename`.
- A class the module declares but does not export was in the scan. So
  `sub g(Hidden $h)` compiled, where rakudo rejects it.

The modules a unit `use`s are loaded before that check runs: at parse time for
a program (ADR-17558), by the pre-run for an `EVAL`. The check now asks each
loaded module for its export stashes under the tags the `use` names.

A module that computes its imports in a `sub EXPORT` hook, and one not loaded
before the check, are still scanned. Retiring that scan is the rest of #13441.
