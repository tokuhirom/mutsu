# A variable passed to a typed named parameter keeps the method fast binder

A method call that passed a variable to a typed named parameter (`Bool
:$merge-clones` given `:$merge-clones` or `:flag($v)`) always fell back to the
general binder. The fast binder's precomputed type check ran on the argument
as passed, which for a variable is its container, so the check refused it. A
literal (`:!flag`) or an untyped parameter stayed on the fast path. The
fallback cost about 17k instructions per call.

A typed `$` parameter is read-only, so it now checks and binds the value the
variable holds, as the light sub binder already did. A Proxy or an element
reference is still left to the general binder, which fetches it.

ML::TriesWithFrequencies passes `:$merge-clones` on every recursive `merge`.
Its `trie-create` of 6,400 word pairs (#15235) drops from 1,980M to 1,731M
instructions (-12.6%, warm run), and from 2.04 s to 1.53 s wall clock (median
of 5, release), against rakudo's 0.49 s: 4.2x to 3.1x.
