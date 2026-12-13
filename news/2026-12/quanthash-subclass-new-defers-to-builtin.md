# A QuantHash subclass's `new` defers to the QuantHash's own `new`

A user `new` of a `Set`/`SetHash`/`Bag`/`BagHash`/`Mix`/`MixHash` subclass
that `callwith`s or `nextwith`s now reaches the QuantHash's own constructor,
which takes the elements positionally. It reached `Mu.new` instead and died
with "Too many positionals passed". Clifford's `class MultiVector is Mix`
builds its basis blades that way (`multi method new(Str $)` `callwith`s an
`Int`) and now passes.
