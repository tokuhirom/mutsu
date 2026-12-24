# Fixes for the December REA sweep

- `%!h{$id}<list>.push: $($n)` on a missing key died with "Cannot modify an
  immutable 'Any' type object"; so did the same call on a missing array
  element (#23426, #23428, #23429).
- `multi f(Str)` beside `multi f(E)`, `E` an enum of strings, is no longer
  ambiguous for a value of `E`: an enum is narrower than its values' type,
  whichever type that is (#23431).
- `class K is R` with a parametric role `R` inherits the role's pun, as it does
  for a role without parameters. The class may now define a method the role
  declares as a `multi` (#23425).
- `has Inner @.x` and `has Inner %.x` take the `my class Inner` of the block
  the class is declared in, not an outer class of the same name (#23427).
