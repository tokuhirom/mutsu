# A `Map` entry that is a container can be written

- `Map.new((a => $x))` keeps the container of `$x`, so `$m<a> = 3`, `$m<a> += 3`, `$m<a b> = 3, 4`, `f($m<a>)` with an `is rw` parameter, `$_ = 3 for $m.values` and `.value = 3 for $m.pairs` write `$x`. They died with "Cannot change key 'a' in an immutable Map". A bare value (`Map.new((a => 1))`) and a new key are still refused.
- `(a => $x).Map` and `my %h is Map = a => $x` keep the container as well; they copied the value.
- `Map.Hash` makes containers of its own: a write to the new Hash changed the variable that the Map held.
- `return |@a`, `slip @a` and a last statement `|@a` hand out the element containers of `@a`: `$_++ for f()` writes to the array.
