# An `our sub` of a block keeps `state`, and `EVAL` in it means the block's variables

In a block of a package body (#25850):

- The `state` variables of a `my sub` that an `our sub` beside it calls kept
  restarting: `class A { { my sub h { state $n = 0; ++$n }; our sub f { h() } } }`
  answered 1, 1, 2 for three calls of `A::f()`. It counts on now.
- `h() = 5`, with `h` such a sub that `is rw`, no longer dies with "Unknown call: h".
- `EVAL q[$z]` in an `our sub` or a method of the block reads the block's `$z`,
  not the one of the package body around it.
- An `our proto` keeps the candidates declared beside it.

Besides, `for @$z { $_++ }` in a sub of a module writes the elements of the
module's `$z`, and not those of a copy.
