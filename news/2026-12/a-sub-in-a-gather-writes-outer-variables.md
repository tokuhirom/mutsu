# A `sub` inside a `gather` or a closure writes the outer variable

`my $i = 0; my @r = gather { sub f { $i++ }; f(); take $i }` now leaves `$i` at 1.
A named sub declared in a `gather`, or in a block that runs below a caller with a
variable of the same name, wrote a private copy before (#23982).

In a closure, `@y = LIST` as a value is the array `@y` itself, so
`(1..2).map({ @y = $_, $_ })` collects the same array twice, and a `Nil` in the
list becomes the default of `@y`, as it does outside a closure.
