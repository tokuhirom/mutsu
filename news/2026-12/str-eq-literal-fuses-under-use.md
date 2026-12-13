# `$x eq 'literal'` stays one op in a file that has a `use`

`$local eq 'literal'` and `ne` compile to one fused op that compares the
variable's string in place. In a unit or block with a `use`, the compiler
gave up the fused form, because every built-in operator there gets a prefix
that brings imported operator candidates into scope. The fused op now takes
that prefix too, and its slow path already asks those candidates, so a
module's own `eq` candidates still answer inside the importing block.

A loop of `eq` and chained `<=` tests in a file that loads JSON::Fast ran
7.7% more instructions than the same loop without the `use`, beyond the cost
of loading the module. It now runs 1.6% more with the JIT and 8.4% more
without it, down from 17.6% (#18211).
