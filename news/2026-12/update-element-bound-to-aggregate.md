# More writes reach the container behind a subscript

- `@l[2] := @v; @l[2] .= reverse` and `%h<a> += 1` for an element bound to an
  Array or a Hash assign to that container. They died with "Cannot modify an
  immutable Array". The same holds for `(@v, 3)[0]` and for `my \q = @l[2]`.
- `my $c = \($v); f($c[0])` hands an `is rw` parameter the container of `$v`;
  `given $c[0]` and `temp $c[0]` use it as well.
- `$p.value[0] = 7` writes the value of a Pair. The write was lost.
- `++` steps a Proxy whose FETCH answers an element that does not exist yet.
- `given` and `temp` work on `my \s = %h<missing>`.
