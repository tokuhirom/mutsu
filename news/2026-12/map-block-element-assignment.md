An element assignment at the end of a `map` block now returns the same
container as the assignment outside the block. In
`$_++ for map { @a[$i++] = $_ }, 1, 2`, each increment reaches the stored
element and each index runs once. A `List` retains the containers, while
`join` and array assignment read each value before the next iteration can
overwrite it (#23890).
