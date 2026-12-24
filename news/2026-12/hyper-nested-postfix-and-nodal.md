# Hyper operators on nested lists, and other findings of RakuLaws

- `(1,(2,3))»i` and a hyper postfix operator of the user go down to the
  numbers: `(0+1i (0+2i 0+3i))`. A nested list was turned into its length.
- `».&size` calls a sub declared `is nodal` with each element whole.
- An element of a range has the type of the range's start: `(1e0..3e0)[0]` is a
  Num.
- `.^mro_unhidden(:roles)` keeps the roles a class composes itself when a hidden
  parent has them too.
- The error for an unknown variable trait has its `type`, `subtype` and
  `declaring`, and Rakudo's text (#23670).
