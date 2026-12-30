# A list assignment tells accessors from arrays

- `($a, $o.list) = 5, 6, 7` stores one value in an `is rw` accessor that is named `list` or `hash`. It is still the rest of the list for `@$r`, and for `$r.list` of an array.
- `($i, @a[$i++][$i]) = 5, 9` evaluates a subscript that follows one that runs code after that code, and `@a[$i++; $i]` runs its subscripts once.
- `++«` and `--«` refuse the elements of a `Map`.
