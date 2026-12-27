# Each run of a scope makes its own `my sub` object

`sub mk() { my sub f() { 1 }; &f }; mk() === mk()` said `True`: two routines were compared by package
and name. `===` and `eqv` now compare the code objects themselves, as `.WHICH` does, so `.unique`,
clones, and the candidates of a `multi` are told apart too (#24950).

A closure or routine that mentions `&f` keeps the object of the run it was made in, also after the
scope has run again; before, `.WHICH` of such an `&f` changed with every read.
