# A sub or block that only computes on integers runs without a call frame

`sub rotl(uint32 $n, $b) { $n +< $b +| $n +> (32 - $b) }` or
`{ $^x +^ ($^y +| +^$^z) }` given `Int`s is evaluated directly on machine
integers. A result past 64 bits, another kind of argument or an operator of
the program's own takes the ordinary call, with the same answer. `+<`, `+>`,
prefix `+^`, `div` and `mod` on small integers are cheaper too.
