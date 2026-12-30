# Slice stores read their values first

`$o.m<a b> = $o.m<b>, $o.m<a>` swaps the two elements; before, one value was
lost or the program recursed without end. The same holds for `@a[0][0, 1]`,
`f()[0, 1]` and multi-dimensional slices. A slice of what a sub or method
answers now also checks each value against the element type, gives an element
without a value the container's default, answers the list of what was stored,
and calls `AT-KEY` / `AT-POS` of an object once per key.
