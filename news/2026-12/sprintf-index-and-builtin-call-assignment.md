# `sprintf` with an explicit index, `"a" x *` and assignment to a built-in call

- `sprintf('%s %1$s', 1, 2)` is `1 1`. A format with an explicit index died with
  a wrong argument count when a plain directive, or an argument no directive
  reads, stood next to it.
- `"a" x *` primes like every other infix, so `("a" x * x *)(2, 3)` takes two
  arguments and its gist shows the source.
- An assignment to a call of a built-in routine assigns to its result:
  `push(@a, 3) = 7, 8` stores into `@a`, and `uc("a") = 1` says "Cannot modify an
  immutable Str (A)" instead of "Unknown call: uc". `values(%h)[0] = 3` writes
  into the hash as `%h.values[0] = 3` does.
- The bytes in a "Malformed UTF-8" error are the ones Rakudo names (#23819).
- `has @.l is List = 1, 2` is refused at compile time with `X::Comp::NYI`, as in
  Rakudo, for every container type a trait names. `has @.l is array[int]` is
  accepted, and a capitalized trait that names no type runs the user's
  `trait_mod:<is>` or is refused as unknown instead of being ignored.
- The errors about private method calls are word-wrapped and quoted like
  Rakudo's.
