# Multi dispatch decides more candidate sets once per argument-type key

A multi family's dispatch plan answers each argument-type key once with a
precomputed program, unless one candidate needs a per-call check. Two
candidate shapes made the program give up for the whole family, so every
call trial-bound each candidate again (#15786).

- A candidate with a required named parameter (`NotFound :$pos!`) that the
  call does not pass. The key records every named argument's name, so such
  a candidate never binds that call and the program now skips it, whatever
  its parameter types are (a module-private type that the caller cannot
  resolve kept Array::Sorted::Util's `inserts` off the program).
- An untyped `@a` or `%h` parameter. It asks only whether the argument's
  type is Positional or Associative, which the key decides; only a typed
  `Int @a` reads the array's element type.

A call of Array::Sorted::Util's `inserts(@k, $x, @v, $x)` from a script went
from ~730k to ~573k instructions.
