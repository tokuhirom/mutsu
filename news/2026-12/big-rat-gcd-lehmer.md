# Big Rat and FatRat results reduce with Lehmer's gcd

Every Rat and FatRat result is reduced by the gcd of its numerator and denominator.
`num-integer`'s gcd for big integers is Stein's binary gcd, which shifts and subtracts the whole
numbers once per bit, and it is slowest when one operand is long and the other short. Exact
arithmetic on fractions a thousand digits wide (Raku++'s `pi` kernel under
`$*RAT-OVERFLOW = FatRat`) spent about 85% of its time there.

The reduction now uses Lehmer's algorithm (`value::big_gcd`): Euclidean steps on the leading
63 bits in machine words, applied to the full numbers as one linear combination, and one
division before finishing in machine words when an operand is short. `pi` went from 239 ms to
about 135 ms (rakupp 5.12 with `--rat=fat`: 142 ms).
