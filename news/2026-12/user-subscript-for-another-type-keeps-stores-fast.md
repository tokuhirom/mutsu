# A `[ ]` operator for one type no longer slows plain arrays

A module that declares `multi sub postcircumfix:<[ ]>` for its own class (Math::SparseMatrix, Pretty::Table) used to turn off
the short path of every `@a[$i] = $v` in the program, and the compiled loops over arrays. Both now ask whether any
candidate's first parameter takes a plain array, as single element reads already did, and stay on when none does.

An array with a role composed onto it (`@a does R`) reaches a candidate declared for the role (`R:D`) in a sub that
has indexed plain arrays before.
