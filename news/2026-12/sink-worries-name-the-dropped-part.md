# "Useless use" worries name the part that is dropped

A sunk list, `and` / `or` / `xor` chain or `?? !!` is reported part by part, each named by its source
text and pointed at, as rakudo does: `$z = 4, 5;` warns about the `5`, and `1 ?? 2 !! 3 if $x;`
about the `2` and the `3`.

- `0 or 3 xor 4`, `0 || 3 min 4` and the other mixtures of an operator that associates only with
  itself (`xor`, `orelse`, `andthen`, `notandthen`, `^^`, `min`, `max`) with another of its level are
  refused with `X::Syntax::NonAssociative`; mutsu picked a grouping.
- `=row` after an empty `=table` is "=row outside of table", not "Table has no data."
