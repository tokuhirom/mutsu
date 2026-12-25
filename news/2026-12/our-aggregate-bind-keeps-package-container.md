# `our @q := ...` no longer changes an outer `our @q`

`our @q = 7, 8; { our @q := (1, 2) }; say @q` printed `(1 2)`. The bind gives the short name of its
scope another container; the package's own one stays as it was, as `our $q := ...` already did
(#23867).
