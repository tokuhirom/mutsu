# Operators read a `List` that has not run yet as the one item it is

After `my $l = @x.map(...).List`, the first use of `$l` in `min`, `max`, `X`,
`Z`, `[+]`, `+|`, `^$l`, `0..$l`, `map(..., $l)`, `grep`, `first`, `abs` or
`substr` saw an empty list, so the result was silently wrong. They now read its
elements first.
