# Multi methods on `UInt`, integer subsets and literals cache their winner

A `multi method` with a `UInt` parameter, a `subset` that is one comparison
with an integer, or an `Int` literal used to rank and trial-bind its
candidates on every call. The outcomes of those comparisons now join the
argument types in the resolution cache's key, and a call plan is replayed
under them.

A method parameter typed with a user class and `:D` (`Node:D $n`) now takes
the same light call frame as one without the smiley.
