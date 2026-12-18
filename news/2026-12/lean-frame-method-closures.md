# Methods that create closures take the lean method frame

A planned method call whose body creates a closure (a pointy block stored in an attribute, a
`map` block, a returned closure) now runs in the lean method frame instead of the general fast
binder, as `BUILD`/`TWEAK` bodies with closures already did. The closure still captures the
frame's variables and `self`, and a `return` inside it still returns from the method. A method
that builds one closure per call went from 24.5k to 21.9k instructions per call; the a-star
search of Anton's Grid-graph benchmark (40x40), whose heap normalizes its comparator in such a
method, runs 1.6% fewer instructions overall (#18267).
