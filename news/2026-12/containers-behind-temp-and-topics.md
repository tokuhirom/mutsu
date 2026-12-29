# `temp`, `my $t := p` and topics reach the container they name

- `temp @a.head = 9`, `temp %h.AT-KEY('k') = 9`, `temp $list[0] = 9` and `temp a = 5, 6` of a
  sigilless name save the container and restore it at the end of the block.
- `my $t := p` in a routine with `\p` binds the argument itself: an Array stays an Array, and
  `$t = 5` writes a Scalar that holds one.
- `given $y.item { $_ = 3 }`, `given do { $y } { … }`, `given try $y { … }` and the same topics of
  `with` write the variable, and `item($y)` passes it to an `is rw` parameter.
