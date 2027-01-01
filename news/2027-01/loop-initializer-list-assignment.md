# The initializer of a C-style `loop` takes a whole list

`loop (my @s = [1, 0], [1]; ...)` assigned only the first item, `[1, 0]`, to
`@s` and dropped the rest; `my %h = a => 1, b => 2` lost its second pair in the
same place. An array or a hash declared there now takes the whole list, as it
does outside the loop.
