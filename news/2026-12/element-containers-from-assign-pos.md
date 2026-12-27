# `ASSIGN-POS` and `ASSIGN-KEY` answer the element's container

`my $r := @a.ASSIGN-POS(0, 6); $r = 7` now writes to the element, and so do an
`is rw` parameter, a topic and the tail of an `is rw` routine or a block. `AT-POS`
and `AT-KEY` as the tail of an `is rw` routine or a block hand out the element too.
A `Str` or `Rat` index of `ASSIGN-POS` is read as an `Int`.

`:=` also checks more:

- A parameter declared `Int $x is copy` refuses `$x := "a"` in the body. Release
  builds used to accept it.
- An object of a class that does `Associative[Any, Int]` binds to `my %h{Int}`.
- A bind to a variable of a coercion type (`my Int(Str) $x`) takes a value of the
  target or the source type and refuses any other.
- A typed attribute refuses a variable or `Nil` that does not fit its type:
  `has Int $.x; ... $!x := $str` used to be accepted.
