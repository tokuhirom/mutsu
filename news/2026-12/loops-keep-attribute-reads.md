# A loop reads the attributes of an object it does not change once

`$p1.distance-to($p2)` in a hot loop already ran as machine code, but it fetched `$p1`'s attributes
through a helper in every iteration, although nothing in the loop could change them. That was nearly
all the time `benchmarks/method-call.raku` spent. The loop now keeps such a value in a register. It
reads it again after every poll, the point where another thread's store becomes visible, and a loop
that can store into an attribute or an array element keeps nothing.

The timed section of `method-call` takes 0.25 ms instead of 0.70 ms.

Reading an element of a list in the last expression of a block (`-> $A { $A[4], $A[0] }`) asked four
questions that only matter when the variable holds no list. It asks them no longer: such a block runs
about 20% faster, and `bench-ripemd-rounds` needs 4% fewer instructions. Blocks of that shape can now
also be compiled to machine code.

`val` and `%*ENV` no longer copy a string that spells no number.

`@a.grep(...)` no longer stores back the elements it left alone, which every pass over the same array
paid for.

Memory use does not change, apart from two short-lived copies less for such an environment variable.
