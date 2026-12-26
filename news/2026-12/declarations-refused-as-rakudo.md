# Declarations are refused and accepted as rakudo does

- `is default(...)` on a native variable or attribute is refused while the unit
  is compiled, also in code that does not run; `is default` alone on an
  attribute stands for `is default(True)`.
- `my foo (3)` with an undeclared type is refused, and parentheses that stand
  apart from a type are a list, not a coercion: `my Int () = 1`.
- `my ($a, @!) = 1, 2`, `sub f(%/) { }` and `my ($a, @_) = 1, 2` in the mainline
  work.
- `&?BLOCK` in the default of an attribute is a `Method`, and the block of a
  unit is named `<unit>`.
- A native array names the native type and the value it cannot take.
