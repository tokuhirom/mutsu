# `try { ... }` and `$!` run in compiled method bodies

The specializing tier (ADR-22989) no longer hands a method to an interpreter
frame for these statements:

- A plain `try { ... }` (no `CATCH` or `CONTROL`), `my $x = try { ... }`, and
  `$!` read after it.
- A call of a method that takes a `*@args` slurpy.

`with $!attr { ... }` whose block never uses `$_` now compiles to a plain
branch, as it already did for a computed value.
