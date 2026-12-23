# Element stores into a Slip and into slices of a list

A `Slip` held in a variable, a hash, an argument or an attribute is now stored
to as a list is: `my $s = @a.Slip; $s[0] = 7` sets `@a[0]`, where it replaced
the whole Slip by `[7]` before. An element without a container of its own
refuses the store with "Cannot modify an immutable Slip".

A slice of a list or a Seq stores into the containers its elements have:
`my $l = ($x, $y); $l[0, 1] = 7, 8`, `(|@a,)[1, 0] = 7, 8`,
`(@a.map({ $_ }))[*] = 7, 8` and `@a.values[*-1] = 7`. These were refused or
had no effect.
