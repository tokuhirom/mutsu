# What a call, an `EVAL` or a hyper assignment answers can be written to

An empty container reached through an accessor, a call, a parenthesized
element or a declaration now gets the levels that a chain of subscripts asks
for. `$o.x<a><b>.push(3)`, `$o.x<a><b> := $r`, `f()<a><b> = 1` and
`(my $z := $x)<a><b> = 1` used to die or to lose the write.

- `EVAL(q/$y/) = 5`, `EVAL(q/$y/)++` and `my $r := EVAL q/$y/` reach `$y`.
  `q/$y/.EVAL` and `EVALFILE` answer a value.
- `@a »+=» 1` answers `@a` itself, so `(@a »+=» 1)[0] = 7` and
  `for (@a »+=» 1) { $_++ }` write its elements. Beside a list on the right the
  answer is a new array with the same elements, and `@a »=» 3` answers a copy.
- `@a.lazy[0]++`, `@a.lazy[0, 1] = 5, 6` and `@a.lazy.head = 5` write the
  elements of `@a`. A step on an element that is a plain value is refused.
- An element store into a type object or `Nil` names it in the error, as
  Rakudo does.
- `sub f { EVAL q/$y/ }` keeps to the `$y` that `f` sees when the calling block
  has a `$y` of its own.
- A user-declared `postcircumfix:<[ ]>` is asked where the element is wanted
  as a container, too: for an argument, the source of a bind, and the last
  statement of an `is rw` routine.
- `my \z = @a<x>` and `my \z = $u[Any]` fail as the plain subscripts do.
