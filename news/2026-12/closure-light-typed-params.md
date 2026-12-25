# Calls of blocks with typed or hyphenated parameters are 6 to 8 times faster

A pointy block whose parameter was typed with a smiley (`-> Int:D $n`), with
`UInt`, `Bool`, `Rat`, `Real` or `Numeric`, or had a hyphen in its name
(`-> $points-per-step`), took the general call path: about 2.1 to 2.6
microseconds a call. Such a block now takes the same short path as
`-> Int $n`, about 0.35 microseconds, for plain arguments of the type.
