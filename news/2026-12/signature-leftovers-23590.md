# Literal parameters, stray named arguments and native assignments

- A literal parameter (`multi f(7)`) ranks as its type plus a constraint, so it
  ties with `Int $x where …` and the first declared wins.
- A named argument passed to a block without a signature (`{ $_ }(foo => 1)`)
  is an error.
- The result of assigning to a native variable has no container, so
  `f($native = 1)` no longer binds an `is rw` parameter.
- An invalid type smiley (`Int:foo`) is refused wherever a type is written, and
  the error has a line.
