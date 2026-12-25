# A nested `our` leaves the package body's `my` of the same name alone

`module M { my @q = 3; { our @q = 5 }; our sub g { @q.push: 1 } }` declares two
variables. The subs and methods of the body reached the `our` for arrays and
hashes, and a plain `$q = 8` in a sub stored to the `our` scalar. They now read
and write the `my`; a routine declared beside the `our` means the `our`. An
`our @q` in an `if` branch or in an `EVAL` no longer replaces the enclosing
`my @q` either (#23622).
