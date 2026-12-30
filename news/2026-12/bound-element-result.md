# The value of an element bind is the container

- `(@a[0] := @b[0])++` failed or changed a copy; it now changes the element that was bound. `+=`, `.=`, `=` and an `is rw` parameter reach the container as well, for arrays, hashes and nested elements.
- `(my $y := $x).=succ` and `(my \y = $x) += 4` change `$x`.
- `for (@a[1] := @x) { }` runs over the elements of `@x`, not once over the array.
- A routine that is not `is rw` and ends in `%h<x> := $x` returns the value, not the container.
