# The rows of Z, X, zip, cross and roundrobin hold their operands' containers

A row is a List, so it holds the containers of its items:
`for $x Z @a[0] { .[0] = 9 }` writes `$x`, and `my @r = $x Z 5; $x = 2` shows
the 2 in the row. This now holds for variables, elements, slices and arrays in
`Z`, `X`, `zip`, `cross` and `roundrobin`; before, only the elements of a whole
array were held, and only by some of them.

A comma list also holds the container of a variable whose value is an array, a
list or a hash: `my $x = [1, 2]; my $l = ($x, 3); $l[0] = 9` writes `$x`.
