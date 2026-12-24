# Shaped-array bounds, loop exit phasers, list counts and endless `.sort`

- An index outside a shaped array is refused wherever it names an element: `@a[*-3]`, negative indices, slices, `:k`/`:kv`/`:p`, `:delete`, several dimensions, native arrays and subscripts passed as arguments. Before, many of these answered `Nil` or stored nothing.
- `LEAVE`, `KEEP` and `UNDO` of a loop body run in one reverse declaration order, also when `next` or `last` leaves the iteration.
- `.pick`, `.roll`, `.pickpairs` and `.grab` take a range or a list as the count, meaning its number of elements (`.pick(1..3)` picks three).
- `(1..*).sort` is the lazy `Seq` of the range instead of an error.
- `sub f($?x)`, `-> $?x { }` and `my $?x` report the reserved `?` twigil as Rakudo does, and a pointy block refuses `$=x` and `$^x` parameters.
