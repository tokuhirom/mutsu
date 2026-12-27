# Multi-dimensional subscripts of user objects, and roles added to core types

- `$o[*;0]`, `$o[1;*-1]` and `$o{"a";"b"}` of an object with its own `AT-POS`
  or `AT-KEY` call those methods, one dimension at a time. Most of them
  answered `Nil`, and an error of the method was lost. `$o[0;1] = 5` calls
  `ASSIGN-POS(0, 1, 5)`. `$o{"a";"b"} = 5` on an object that is not
  `Associative` throws; the value was dropped (#25189).
- `@a.AT-POS(1, 1)` and `.EXISTS-POS(1, 1)` work after something was bound to
  `@a[1]`, and when the row is a range, a `Seq` or an object.
- After `augment class Int does R`, an `Int` is accepted where an `R` is
  asked for, in `~~`, parameters and multi candidates (#25190).
- An `EVAL` knows the names of an enum whose list is computed (#25190).
- `multi infix:<zz>` candidates that tie throw `X::Multi::Ambiguous`, not
  `X::Multi::NoMatch`.
- `.classify([...])` of a string that is no number throws; an enum value
  answers `EXISTS-POS` for a list; `.tree(&elems)` takes a core routine.
