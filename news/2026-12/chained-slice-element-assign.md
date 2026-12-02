# Assigning through a slice indexed again writes the selected element

A slice indexed again, as in `$n[0..0][0] = 6`, `@a[0..1][1] = 7` or `%h<a b>[1] = 5`, picks one element of the slice. Since a slice hands out the target's own elements, the assignment writes that element of the target. mutsu read the slice as an autothread over its keys and stored `$n[k][0] = 6` for each key `k`. So `my $q = 1; my $n = ($q, 2); $n[0..0][0] = 6; say $q` printed `1` instead of `6`.

The chained element store now becomes the single-level store `$n[keys[i]] = v` (or `%h{keys[i]} = v`) when the first subscript is a slice and the second is an index within it (#19890). An index past the slice's end still raises nothing; that is #19993.
