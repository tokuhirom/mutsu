# Lehmer's gcd runs over machine words, and `infix:<gcd>` uses it too

The Lehmer gcd that reduces big `Rat` and `FatRat` results (#22608) applied each
pass's 2x2 cofactor matrix with `BigUint` multiplications and additions, four
temporaries per pass, and handed a pair with a short operand to num-integer's
binary gcd, which shifts the long operand one bit at a time.

It now keeps both operands as vectors of 64-bit words. A pass applies its matrix in
one loop with one widening multiply per word (cofactors stay below 2^62, so each
sum fits an `i128`). When one operand fits in 128 bits, the other is first reduced
modulo it by a single division. `$a gcd $b` on big integers goes through the same
routine instead of the binary gcd.

On Raku++'s `pi` kernel (1000 digits, `-MRatFat`, profiling build): 89 ms -> 68 ms,
942M -> 673M instructions, the gcd itself 758M -> 512M (#22603).
