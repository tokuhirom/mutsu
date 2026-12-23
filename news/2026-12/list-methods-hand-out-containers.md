# A list made by `.map({ $_ })` holds the Array's containers

`my $r := @a.map({ $_ }); $r[0] = 9` writes the element of `@a`, as does a
`for` loop over `$r`. The same holds for the list assigned to a scalar, slipped,
placed in a list literal, incremented with `».++`, or read with `[0]` for an
`is rw` parameter or `.VAR`, and for the other methods that hand on the items
they get (`.sort`, `.reverse`, `.unique`, `.values`, ...). mutsu copied the
values, so the write died or was lost. An `@` variable still copies on
assignment (#23332).
