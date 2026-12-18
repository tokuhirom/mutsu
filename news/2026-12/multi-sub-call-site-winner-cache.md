# A multi sub call reuses its winner for the same argument types

A call to a `multi sub` whose winner the registry resolves (the usual case for a mainline
`multi`) took the whole generic dispatch on every call: the candidate resolution, then the
by-definition entry. The light-call cache for multis was only filled for a winner already in the
caller's compiled table, which such a call never has.

The first call now records the winner, with its own compiled body, under the argument type keys,
so later calls with the same types go straight to the winner's positional bind. A
single-candidate `multi sub b(Int $k, Numeric $x)` call costs 10.9k instructions, down from 18.6k
(the same `only sub` costs 7.4k). Building the type key also no longer reallocates for a variable
argument.
