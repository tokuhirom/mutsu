# Lazy arrays over infinite sequences keep their identity

After the unbounded ranges, the next family of lazy sources now moves into the `@` array itself (ADR-19760): an infinite `...` sequence, an infinite `map`/`grep` pipe and a slipped infinite list. `@a = 1, 2, 4 ... *` keeps `@a`'s identity, and its elements come from the sequence on demand. A finite lazy source (a `gather`, a self-ending generator) keeps the old representation for now.

An array whose lazy tail runs out (a generator that ends with `last`) is eager from then on: `.is-lazy` is False and `say`/`.raku`/`put` render its elements. A reduction (`[\*] @p`) and a `...` sequence seeded by a lazy array read it lazily.

The `...` operator now also takes any infinite pipe as its left operand: `(1..*).map(* * 2) ... 10` was "Cannot endpoint from an empty list", and is `(2 4 6 8 10)` as in rakudo.
