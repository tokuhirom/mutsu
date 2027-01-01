# An element that does not exist is copied into a hash as its value

`my %g = <a b> Z=> (%h<x>, %h<y>)` kept each value connected to the missing
entry of `%h`: a later `%g<a>++` wrote `%h<x>`. The values are now copied, as
those of entries that exist already were. So are they by `%g<a> = $list.head`,
`%g{.key} = .value for ...`, a slice (`%g<a b> = $list.list`), `@g[0;1] = $_`
and a `*%named` parameter. `$pair.value = 4` writes the entry that the pair
stands for.

`($list)>>.defined` answers `False` for such an element also where the result
is stored or passed on.
