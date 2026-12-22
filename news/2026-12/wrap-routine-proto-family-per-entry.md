# A wrap of a routine's own proto family stays on that call

`sub t { proto sub m(|) {*}; multi sub m(Int) { 'i' }; &m.wrap(...); m(1) }`
added one more wrapper on every call of `t`: the chain was kept once per
declaration, as it is for a family with an implicit proto. A `proto` a
routine declares is a new clone on each call of the routine, so its
family's wraps now start empty again on the next call, as in rakudo
(#20889).
