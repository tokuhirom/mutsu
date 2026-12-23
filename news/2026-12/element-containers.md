# The element of a Buf, a QuantHash or a multi-dimensional array as a container

- `my $x := $buf[0]`, `given $bag<a> { $_ = 5 }`, `for $buf[0, 1] { $_++ }`, and
  an `is rw` or sigilless argument write the Buf element or the weight of a
  SetHash / BagHash / MixHash. The write was lost or died.
- `($buf[0], $buf[1]) = ($buf[1], $buf[0])` swaps, and `temp $buf[0] = 9`
  restores the element.
- `$buf[0] := 5` and `$bag<a> := 5` die with `X::Bind`; they replaced the
  Buf or stored a weight.
- `for @a[0; 1] { $_ = 9 }` and `given @a[0; 1]` write the element, as does
  `for $x[0, 1]` when `$x` holds an array (#23213).
