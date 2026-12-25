# `pair` and `Pair.new` keep the container of their value

`my $p = pair("a", $v); $v = 2` leaves `$p` as `a => 2`, and
`Pair.new("x", @a[0])` follows `@a[0]`, as `"a" => $v` already did. `pair`
keeps the type of its key and refuses one or three arguments.

`&pair` takes two parameters, so `<a 1 b 2>.map(&pair)` gives two pairs and
`[[&pair]] 1, 2` works. `.map` also takes two elements at a time for a core
operator of two operands: `(1, 2, 3, 4).map(&infix:<+>)` is `(3 7)`.
