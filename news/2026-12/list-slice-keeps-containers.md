# A slice of a List keeps the List's containers

A `List` built from a variable holds that variable's container: in
`my $c = ($x, 2, 3)`, `$c`'s first element is `$x`'s container. Rakudo's
slice of a List hands back the elements themselves, containers included, so
`my $s = $c[0..1]; $x = 5; say $s[0]` prints `5`. mutsu decontainerized each
selected element and printed `1`, the value `$x` held when the slice was
taken (#19883).

A Range slice and a list-index slice of a `List`, or an itemized one, now
keep a container element as the container. An `Array` slice already kept its
element containers. An element read (`$c[0]`) still reads the value.
