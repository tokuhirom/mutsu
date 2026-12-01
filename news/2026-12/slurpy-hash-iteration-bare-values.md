# `for %_` over a slurpy Hash hands out bare values again

Iterating a bare-valued Hash (a slurpy `*%_`, Match captures) or a Map with
`for` minted each Pair's value as a live hash-entry reference. Since the Pair
`.value` accessor lane hands that reference out unchanged, `for .value` saw a
container and iterated a Hash value once as an item instead of over its
pairs, so PURL's `from-identity(..., qualifiers => { ... })` died with
"No such method 'key' for invocant of type 'Hash'" (#19814). Such hashes have
no element Scalars, so the iteration Pair now carries the stored value itself,
as rakudo's `nqp::iterval` does; an ordinary Hash keeps its live element
references.
