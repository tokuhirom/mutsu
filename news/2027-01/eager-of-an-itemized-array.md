# `for $x.eager` runs over the elements of the array in `$x`

`.eager` on an array held in a scalar, or on an array that is an element of
another container, answered the array still itemized, so a `for` loop ran once
with the whole array and `my @a = $x.eager` stored it as one element. It now
answers the plain array, as Rakudo does.
