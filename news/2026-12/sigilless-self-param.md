# A sigilless `\self` parameter is the body's `self`

`my &g = sub (\self) { self + 1 }; g(5)` answered `1`: the binder treated
the sigilless parameter like a `$self` parameter and stored the argument
under the reserved `$self` lexical, while the body's `self` term read the
parameter's own term slot. A sigilless `\self` now declares the term `self`
like any other sigilless parameter. Getopt::Advance's parser runs its
option-set checks through `&!optcheck = sub (\self) { self.owner.check() }`,
so radio and forced option groups never rejected bad input (#20540).
