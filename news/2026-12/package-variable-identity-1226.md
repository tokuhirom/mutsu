# `=:=` compares the container of an `our` or outer variable

- `$a =:= $x`, where `$a` is a package's `our` variable or a lexical the running
  sub closes over, compares the two containers. It compared the names, so an
  `is rw` parameter given `$M::a` was "another" container and one given an
  unrelated `my $a` was "the same" (#24514).
- Code in a regex that assigns a `&` variable of the enclosing scope,
  `"ab" ~~ / a {&x = {9}} /`, changes it (#24508).
