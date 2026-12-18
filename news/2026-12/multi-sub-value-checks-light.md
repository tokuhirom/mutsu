# A multi sub with `UInt:D` or `where` candidates skips re-ranking per call

A `multi sub` family whose candidates read a value (a `where`, a subset such as `UInt`) keeps a
stage program that checks only those values per call, and a call whose winner the registry
resolved now records that program with each candidate's own compiled body, so the next call with
the same argument types runs the checks and goes straight to the winner. A `:D` or `:U` smiley on
a parameter no longer keeps a candidate out of that program (the argument type key already
carries definedness). One `multi sub b(UInt:D $k, Numeric:D $x)` call costs 13.5k instructions,
down from 29k.
