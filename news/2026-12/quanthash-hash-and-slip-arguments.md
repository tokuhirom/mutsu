# A Set is one value to the list routines and one index to `[ ]`

A `Set`, a `Bag` or a `Mix` is no list to `X`, `cross`, `produce`, `reduce`, `minmax` and `hash`:
each now takes it as one value, as rakudo does. `minmax` also keeps it as the endpoint, and refuses
a `Seq` that is one of several values.

In `[ ]`, a `Set`, a `Bag`, a `Mix` or a Hash in a `$` names the element its number of entries does:
`@a[$hash]`, `@a[$set] = 1` and `@a[$set]:p` read or store one element where they found none or died.
A bare Hash is the slice of its pairs in `[ ]` and in `{ }`, and a `Slip` is a slice for the
adverbs too.

Smaller ones: `join` refuses a separator that is no `Cool`, `sum($range, 9)` shifts the range as
`+` does, `.list` and `.cache` of a `Slip` are the `Slip`, and a List no longer matches a native
array.
