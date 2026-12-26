# Native arrays refuse what they cannot hold

`array[int].new("a")` and `my int @a[2;2]; @a[0;1] = "x"` stored the value
unchecked; they are errors now. The errors of a native array read as rakudo's:
a store of one element names its position ("assignment to int array element
#0").

`my @_` is refused in a method and in a block with a signature, where
`my ($a, @_) = 1, 2` works. `Int (Str) $x` with a space is no coercion.
