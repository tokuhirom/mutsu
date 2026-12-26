# `EVAL` of a literal expression, `:exists` and `join` are cheaper

The parser no longer remembers plain numbers and whole-text expressions it
will not read again, nor rebuilds an expression that holds no `o` operator.
The compiler compares routine names without copying them. `%h<k>:exists` of a
held key of a plain hash answers from one lookup, and `join` writes integers
and element containers straight into the result.

An `EVAL` in the loop of Anton's Brute-force benchmark costs 211k instructions
instead of 247k, and building one of its expressions 100k instead of 112k
(#23291).
