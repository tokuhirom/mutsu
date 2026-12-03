# `.WHICH` of a typed Array or Hash names its parameterized type

Rakudo's `.WHICH` of a container is its `.^name` and an id: `my Int @a` is
`Array[Int]|…`, a native `my int @n` is `array[int]|…`, `my %h{Int}` is
`Hash[Any,Int]|…`. mutsu always wrote `Array|…` or `Hash|…`. The `.WHICH`
row now reads the parameterized name the container already carries (the
one `.WHAT` and `.^name` answer from), so it matches rakudo for typed,
native, shaped and object-hash containers. Untyped containers and lists are
unchanged (#20161).
