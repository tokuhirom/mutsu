# `.classify` and `.categorize` call their test without a frame

The test and the `:as` of `.classify` and `.categorize` now run as light closure
calls, as the blocks of `.map`, `.grep` and `.first` do. An element whose bucket
is there already is put into it without building the key again.

Two smaller ones from the same profile: `.substr($from, *)` takes the path
`.substr($from)` takes, and a list literal of array elements
(`do for @rows -> $row { ($row[0], $row[1]) }`) reaches an element's container
directly.

A block that ends in a subscript of its topic (`.map({ $_[0] })`) had silently
lost its light call and has it back.
