# `@a[$i][$j]++` steps the element in place

`++` and `--` on an element of an element read it, stepped a temporary and
stored that through the subscripts again. When the rows are ordinary arrays and
hashes, the `Int` is now stepped where it is.

The same statement on a row whose class has an `AT-POS` or `AT-KEY` that is
`is raw` never ended the second time it ran: the element's container was stored
into itself.
