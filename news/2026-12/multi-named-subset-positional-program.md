# Multi subs with a `UInt:D` positional and named parameters are chosen once per argument types

A multi candidate such as Math::Polynomial::Chebyshev's
`multi sub chebyshev(UInt:D $k, $x, Str:D :$type = 'T', :$method is copy = Whatever)`
re-ran the general candidate walk, trial-binding every candidate, on each
call: its named parameters and `is copy` needed the general matcher, and the
`UInt` subset reads the argument's value, so the dispatch plan could not
answer it once per argument-type key.

Such a candidate is now split: the general matcher answers, once per key, a
copy of it with its positional subset constraints set aside, and each subset
check (`UInt`'s `>= 0`, a user `subset`) runs per call on its argument. `is
copy` no longer keeps a candidate off the cached path either, since it does
not change which arguments are accepted.

Measured on Anton's Quantile benchmark, whose Chebyshev and B-spline bases are
evaluated through such calls (#22600).
