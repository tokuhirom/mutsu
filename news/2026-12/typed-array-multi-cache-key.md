# A method multi's cached winner depends on a typed Array's element type

The method-multi resolution cache keys each argument by its type. A typed Array (`my Pair @a`, `Array[Pair].new`) was keyed as `Array`, so after `(Pair @kv)` won for an `Array[Pair]`, an `Array[Array[Pair]]` got the same winner and failed to bind. The key now includes the element type.

Text::LTSV's `stringify` has a `(Pair @key-values)` and an `(Array[Pair] @multi-key-values)` candidate and calls one from the other. Its `t/01-basic.t` now passes, as on rakudo (#21253).
