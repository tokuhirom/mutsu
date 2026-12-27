# Declared operators next to an assignment or a pair

An infix that a program declares looser than, tighter than or equivalent to the
`=` now combines with an assignment and with `=>` as in rakudo (#24834):

- `sub infix:<xy> ... is looser(&infix:<=>)`: `my $x = 3 xy 4` stores 3,
  `($x = 1 xy 2)` is `($x = 1) xy 2`, and `(1, 2 xy 3, 4)` is `(1, (2 xy (3, 4)))`,
  because such an operator takes a comma list on its right as the `=` does.
- `a => 1 xy 2` is `a => (1 xy 2)` for an operator at the level of the `=` or
  tighter; `{a => 1 xy 2, b => 3}` is a hash again.
- The initializer of a declaration (`my $x = 1 xy 2`) takes an operator that is
  `is equiv(&infix:<=>)`; a plain assignment does not.

What rakudo refuses is refused: `1 !xy 2` when the operator is not at a level
that answers a Bool ("Cannot negate xy because additive operators are not iffy
enough"), `neg(1)` when only `prefix:<neg>` is declared, and `=~` even where a
program declares it.
