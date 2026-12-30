# A nested `my` in regex code hides the enclosing variable

- `my $e = 7; "ab" ~~ /a { { my $e = 3 } }/; say $e` prints 7. A variable of a
  block nested in a regex's code block, a `where` clause or an attribute's
  trait used to write the enclosing variable of the same name.
- `my \e = Any; { my \e = my $x }; e<a> = 9` is refused also when a closure
  captures the outer `e`.
- `my \e = (@a[0] := f())` is a value unless `f` is known to give a container,
  and `my Int \e = $x` leaves the type of `$x` alone.
