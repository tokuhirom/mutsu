# Faster integer factorization through keyed dispatch and fixed-width GCD

Multi candidates with definiteness constraints can now reuse a dispatch plan's
type checks, including a proven miss. This avoids repeating candidate binding
for integer `gcd` calls when a module adds overloads for other numeric types.

The shared `gcd` primitive also computes magnitudes that fit in 128 bits with
fixed-width arithmetic. Larger values keep the arbitrary-precision path. These
changes speed up the real `Math::NumberTheory` factorization code without
changing the module or its result.
