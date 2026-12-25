# A parallel callback writes the elements of its array

`@a.hyper.map({ $_++ })`, `@a.race.grep(...)`, `hyper for @a { $_ *= 2 }` and
`for @a.hyper { $_++ }` now change `@a`, as they do in Rakudo. Before, the
writes were lost or refused. A write to an element of a `List` or a `Range`
in such a callback dies instead of being ignored (#24188).
