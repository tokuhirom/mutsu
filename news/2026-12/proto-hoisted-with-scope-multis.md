# A scope's proto registers at its entry, so a later multi is a candidate from the start

A `multi` candidate declared later in its scope, beside a `proto`, is now a
candidate from the scope's entry, as in rakudo, where the whole family is a
compile-time fact (#20907):

```raku
proto q(|) {*}
multi q(Int $x) { 'i' }
say &q.candidates.elems;   # 2 (was 1)
multi q(Num $) { 'n' }
```

The scope's `multi`s were already registered at its entry, but its `proto`
registered where it was written, and that cleared the candidates registered
before it. The `proto` now registers at the scope's entry, ahead of the
candidates, and its own statement registers nothing. This covers a routine
body, a block and the unit's top level. An `our proto`, a `proto method`
and a `proto` with traits keep their in-sequence registration.
