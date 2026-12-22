# A Range between two user objects lists its elements

`(Foo.new(1) .. Foo.new(3)).list` was the Range itself, and `.elems` was 1.
Like rakudo's generic Range iterator, such a Range now yields the start and
then `.succ` while the value is not after the end, comparing string values,
whether the Range is a literal or held in a `$` variable (#22966).
