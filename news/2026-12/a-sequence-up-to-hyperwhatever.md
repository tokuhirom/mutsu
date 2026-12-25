# `1 ... **` is `(1)`

Every value matches `**`, so a sequence with that endpoint ends at its first
value, as in Rakudo. It ran on for ever, and passing it to a routine through a
code object used up the memory.
