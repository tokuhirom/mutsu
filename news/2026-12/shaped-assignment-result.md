# Assignment to a shaped array returns the stored value

With `my @a[2]`, binding `my $x := (@a[0] = 5)` now gives `$x` the
immutable value 5. Assigning through it fails and leaves the element
alone. A direct bind to `@a[0]` still reaches the element, as does a
bind to an ordinary unshaped array's assignment result (#23890).
