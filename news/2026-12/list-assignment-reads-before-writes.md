# List assignment names all its targets before it writes one

`($i, @a[$i][$i]) = 0, 9` stored below `@a[0]`: only the last subscript read
`$i` before the assignment. All subscripts do now, the dimensions of
`@a[$i;$i]` and a `* - $i` among them, and `($l, $l[0;0])`, `($r, @$r)` and
`($a.x, $a.x.x)` write into what the variable or attribute held.

`@$r`, `%$r` and `$r.list` in the list take the rest of the values, as an array
or hash variable does: `($a, @$r) = 5, 6, 7` leaves `[6 7]` in `$r`, not `[6]`.
