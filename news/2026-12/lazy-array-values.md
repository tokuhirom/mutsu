# A lazy Array built as a value is an Array by identity

ADR-19760 S2 continues. Several expressions build an Array from a lazy list:

- the `[...]` literal of an infinite list (`[1..*]`, `[1, 2 ... *]`)
- `.Array` of an unbounded range or a lazy pipe
- a slurpy parameter bound to one
- an unbounded range coerced to an `@` attribute or `state` array

Until now these produced an array-context `LazyList`, so `.WHICH` said `Seq|…`. They now build an `Array` whose lazy tail is the list, through one constructor, `Value::lazy_tailed_array`. `.WHICH` is `Array|…`, as in rakudo. The destructuring staging temp keeps the list it pulls from.

An element read inside a list literal (`(@a[2],)`) also reifies the tail now. Before, it answered `Any` for an element not yet pulled.
