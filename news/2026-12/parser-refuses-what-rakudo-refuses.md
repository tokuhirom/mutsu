# The parser refuses mixed list infixes, loose defaults and types declared twice

- `1 ... 3 X 4`, `1 X 5 minmax 7` and other mixes of list infix operators are compile errors that ask for
  parentheses. `(1 ... 3 X 4)` ran without an end before.
- A parameter's default and `where` are tighter than `=`: `sub f($x = 1 ... 5)` and `-> $x = 1 and 5 { }` are
  "Malformed parameter", as is anything else after a parameter (`sub f($x 5)`).
- A package-scoped `class`, `role`, `enum`, `subset` or `module` that names a type already declared in the
  same package, in whatever block, is an `X::Redeclaration`.
- `use v6, 5` and the regex controls `::` and `:::` are refused with Rakudo's errors.
- `for <a <-> b> { … }` iterates over the three words; the `<->` in them was read as a pointy block.

See #23757.
