# `lcm` of machine-width Ints no longer allocates BigInts

`$a lcm $b` converted both operands to BigInt and ran num-bigint's gcd on
every call, even for two small Ints. Operands that fit in 128 bits now take
the binary gcd `gcd` already uses. The product is checked for overflow, and
only a result past 64 bits is boxed as a BigInt.

A loop of 300,000 `$_ lcm 12` drops from 1.46G to 0.56G instructions
(callgrind, release build, second run of each binary).

Found while profiling Math::Sequences (#19680). The Landau sequence there
spends little time in `lcm`, so its time did not change.
