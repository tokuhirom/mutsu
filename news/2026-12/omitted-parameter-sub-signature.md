# An omitted parameter still takes its sub-signature apart

`sub f(:%o (:$x = 5)) { $x }` now gives 5 when `:%o` is not passed. The part
used to get the whole empty container, or nothing for an optional positional
parameter, so its default never applied and a required part was not reported.
The same holds in methods, blocks, multis and nested sub-signatures.

`.raku` and `.gist` of such a signature write `!`, `?` and the traits before
the sub-signature, as rakudo does: `:(:%o! (Any :$x = 5))`.
