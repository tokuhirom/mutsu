# A `Map` attribute takes a list or a set from a variable

`has %.m is Map` given `m => $list`, `m => set("a")` or `m => $(@a[0, 1])` died
with "Odd number of elements"; it stores the entries, as `my %m is Map = $list`
does. `Map($list)` and `Map(set("a"))` do too.

`Map.new("k", @a[9])` no longer hands out the missing element: a write to the
Map's value leaves `@a` alone.
