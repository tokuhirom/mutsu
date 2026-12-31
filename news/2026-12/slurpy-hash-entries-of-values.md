- An entry of a slurpy `*%h` that is a value, not a variable, refuses writes
  as in Rakudo (#25904): `my \t = 4; f(k => t)` with `%h<k> = 9` in `f` dies,
  and so do a literal, a `List` item, a read-only parameter handed on by a
  block, and the implicit `%_` of a method. A term bound to a variable,
  `@a.AT-POS(0)` and `%*ENV<X>` keep their containers, also for
  `my $r := %*ENV<X>`. An item of a `List` that an accessor answers
  (`$o.l[0] = 9`) refuses the write too.
