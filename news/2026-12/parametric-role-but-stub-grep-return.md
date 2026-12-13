# A parametric role with a stub mixes into a value; `return` in a grep `sub`

`&f but Fuzzed[:returns(Int)]` died when the role stubs a method the value
provides (`method signature {...}`). Composing the role with its parameters
also built its pun class, and the pun, a class doing only the role, never has
the stubbed method. Rakudo raises that failure only when the pun itself is
used (`P[Int].new`). The mixin now checks the stub against the value only.

A `return` inside a `sub` passed to `.grep` ran inline as if the sub were a
bare block, so `return False` escaped the enclosing routine. A routine
callback now takes the real call path, as `.map` already did. Test::Fuzz's
generator and fuzz tests rely on both.

`.roll(n)` on a non-integer range (`(0.chr .. 0xc3bf.chr).roll(500)`) built
the range's whole enumeration again for every pick. It is now built once per
call, which took Test::Fuzz's Str sample generator from minutes to well under
a second.
