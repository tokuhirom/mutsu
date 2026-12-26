# What a `BEGIN` does to a block's sub stays on it

A role mixed into a block's sub by a `BEGIN` (`BEGIN { &f does R }`) was lost
when another block, or the code around it, declared a sub of the same name. A
wrap made by a `BEGIN` (`BEGIN { &f.wrap(...) }`) was ignored by a plain call
`f()` in the block. Both now stay on the sub each time its block is entered
([#24456](https://github.com/tokuhirom/mutsu/issues/24456)).
