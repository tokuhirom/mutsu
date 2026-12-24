# Stores through `OUTER::`, `MY::` and `CALLER::` reach the variable

A store through a scope pseudo-package was lost, or died, in several forms:

- to a variable declared further down: `sub f { OUTER::<$d> = 5 }; my $d; f`;
- under a key only the run time knows: `MY::{$k} = 3`, `OUTER::{$k}++`,
  `CALLERS::{$k} = 3`;
- through the root stash: `::<$x> = 5`;
- through a caller's scopes: `CALLER::OUTER::<$d> = 5`;
- with `//=`, `||=` and `&&=`: `OUTER::<$d> //= 7`.

They now write the variable, check its type, and refuse a name the scope does
not have.
