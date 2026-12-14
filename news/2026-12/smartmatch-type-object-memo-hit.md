# A repeat `$x ~~ T` answers from the type-check memo without a scope lookup

`$x ~~ T` against a nominal type remembers its answer per (receiver type,
type) for one registry generation. Every hit still asked whether the name
`T` meant its own type in the running scope: a type-capture resolution and a
term/env lookup of the name, about 2,000 instructions, for each smartmatch.
The operand of a smartmatch is a type object that was already evaluated where
the program wrote it, so a constant or term shadowing the name would have
been the operand, and a lexical class is named by its storage key. A hit now
returns the remembered answer at once; the scope check runs only where an
answer is first computed and stored, as it did before.

ML::Clustering's `find-clusters` smartmatches each point's coordinates
against core types in its distance functions: one step of a 300-point
Find-clusters run (Raku-Application-Benchmarks) went from 2.055G to 1.967G
instructions (-4.3%) (#21074).
