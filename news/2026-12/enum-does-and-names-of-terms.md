# `does` behind an enum's values, comments on constants, terms named like types

- `enum E <a b> does R` applies the operator `does` to the enum's type object,
  as `but` did: an unknown role is an error, two of them need parentheses, and
  the statement answers `Map+{R}`. A `Map` with a role mixed in shows it in
  `.gist` and `.raku`.
- `#|` ahead of `constant c = { ... }` or `my \c = { ... }` documents the block,
  sub or class that the value declares. `.WHY` works on such a value, and on the
  parameters of anonymous code.
- `my \x = 1; class x { }` (and any other type, in either order) is refused as a
  redeclaration.
- `does S` with a subset `S` is "not composable" rather than an invalid type
  name, and these errors point at the type's name or at `also`. The errors of
  `enum E does Foo <a>` and of a second `my \x` have their places too.
