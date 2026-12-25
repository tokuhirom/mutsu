# A pair is complete before `X`, `Z` and `...`

The value of a `=>` pair took the list infix after it: `1 => 2 X 3` was `1 => (2 X 3)`. `=>` is an item
assignment, which is tighter, so it is `(1 => 2) X 3` now, on either side of the operator and in
argument lists, assignments and `for`.

- A sequence over pairs repeats two equal ones (`1 => 2, 1 => 2 ... *`) and otherwise reports that a
  `Pair` has no `.succ`; it counted on from the number the pair was read as. Two equal type objects
  repeat as well.
- Braces around a pair and a looser operator are a block, as in rakudo: `{ a => 1 X 2 }`,
  `{ a => 1, 2 ... 5 }`, `{ a => 1 and f() }`, and so are braces around several statements
  (`{ a => 1; b => 2 }`). They composed a hash.
