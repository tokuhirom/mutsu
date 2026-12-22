# Runtime gaps behind constructs that parse since #22962

Several constructs that already parsed now also run as in Rakudo (#22991):

- `[=~=]`, `[≅]` and `[⩵]` reduce (`[\=~=]` scans as a chain), and `[^...]` /
  `[^...^]` leave out the first waypoint.
- `my $c ∪= 2` (and `(|)=`, `∩=`, `(-)=`, `⊎=` ... on a fresh declaration)
  gives `Set(2)`; `my $c (|)= 2` parses.
- `whenever 1`, `whenever (1, 2)` and `whenever @a` tap the value's `.Supply`.
- `eager 1` is the one-element list `(1,)`.
- A Hash given to `handles` (`handles { up => "uc" }`) is a matcher: `.up`
  is delegated as `.up`.
- `<r a>` in a regex calls `r` with the regex `a` as its argument.
