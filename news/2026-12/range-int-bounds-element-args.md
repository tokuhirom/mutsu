# `Range.int-bounds` writes into array and hash element arguments

`(4..6).int-bounds(@arr[0], @arr[1])` left the elements untouched: the method
call site handed the elements' values to the native row, which could only
write through argument *names*. The call site now produces the element's
container for an `int-bounds` argument on a Range (as it does for `BIND-POS`),
the native entry keeps it instead of reading it, and the row (flagged
`RowFlags::CONTAINER_ARGS`) stores the bound into it (#20855).
