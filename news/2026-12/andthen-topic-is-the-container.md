# `andthen` and `orelse` hand their right side the container

- `(@a[0] = 5) andthen $_ = 6`, `$x andthen s/a/b/`, `@a[5] orelse $_ = 6` and
  `$x andthen -> $y is rw { $y = 7 }` write to what the left side names, and in
  `$x andthen $y andthen $_ = 6` that is `$y`.
- `(($x = 5) = 6) = 7` and `my $x := (@a[$i++][$i++] += 5)` work.
- `my $t := @a[3]; my $u := $t; $u = 6` creates the element.
- `for ($u, 2)>>.Int -> $a is rw` dies with `X::Parameter::RW`: a hyper method
  answers values.
- A "Use of uninitialized value … in numeric context" warning names the line of
  its own statement.
