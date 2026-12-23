# A `for` loop writes through `.map`, `.rotate`, `.unique` and others

`.++ for @a.rotate(1)` and `.++ for @a.map({ $_ })` write `@a` in rakudo: the
methods hand out the elements' containers. mutsu refused such a loop because
its items were bare values. This covers `.map`, `.unique`, `.squish`,
`.rotate`, `.skip`, `.Slip`, `.lazy` and `.toggle`, chains of them, the routine
forms (`reverse(@a)`, `map({ $_ }, @a)`) and `do for` (#23183).

A subscript of such a list is an lvalue too: `@a.skip(1)[0] = 9`,
`@a.map({ $_ })[0]++`, `my $x := @a.skip(1)[0]` (#23298).
