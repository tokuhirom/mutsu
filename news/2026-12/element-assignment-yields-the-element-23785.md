# `(@a[$i++] = 5)` is the element

An assignment to an element yields the element's own container. Only a few
places took it, and only when the subscript could be evaluated twice, so
`my $r := (@a[$i++] = 5); $r = 6`, `for (@a[0] = 5) { $_ = 8 }` and
`(@a[$i++] = "xy") ~~ s/x/z/` died with "Cannot assign to an immutable value",
and `((@a[$i++] = 5)) = 6` stored into two elements. Binds, loops, `given` and
`with`, `s///`, `tr///`, `.=`, `OP=`, `is rw` arguments, captures, pairs, lists,
`=:=` and `.VAR` all name the element now, and each subscript runs once.
