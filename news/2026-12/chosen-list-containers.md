# `slip`, conditions and routines hand out element containers through list methods

`$_ = 0 for slip($a, $b)`, `for (@v if $c).sort { … }`, `for (@v // 0).reverse
{ … }` and `for f().map({ $_ }) { … }` write the variables and elements, and so
does an element of a stored `@v[0, 1].reverse`. An array, a hash or a list that
is an element of a `Seq` takes a list assignment: `$seq[0] = 1, 2`.
