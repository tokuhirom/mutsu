# The `$list[a..b]` fast path keeps a List's containers

Two changes landed on the same day and did not agree. The first, the fast path for
an ordinary `$list[a..b]` slice, read each element through a plain positional read,
and that read takes the value out of the element's container. The second made a
List slice hand back the List's elements as they are, containers included.
`my $c = ($x, 2, 3); my $s = $c[0..1]; $x = 5` must leave `$s[0]` reading 5.
Because the fast path answered first, `$s[0]` still read 1, and assigning through
such a slice died with "Cannot modify an immutable List".

The fast path now steps aside when a selected element is a variable's container.
The general path then keeps that container, as rakudo does.
