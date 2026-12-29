# Slurpy parameters inside a sub-signature

- `-> ($a, *@r) { }` takes a List among the elements apart: `(1, (2, 3))` gives
  `[2, 3]`, not `[(2, 3),]`.
- `-> (+@p) { }` works. It was taken for a plain `@p`, which refused the first
  element.
- `(*@p is raw)` binds the List of the containers.
- `for ((1, (k => 2)),) -> ($p, $q) { }`: a pair in the list is a named part, as
  in the sub-signature of a routine, so this dies.
- `given %h -> (:$k is rw) { }` is refused when it is compiled.
