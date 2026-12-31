# Captures inside of captures in the arguments of a subrule

`<payload(+$<head><size>)>` died with "Type Str does not support associative
indexing": the argument saw `$<head>` as a string. Arguments of subrules,
repetition counts (`. ** {+$<head><size>}`) and blocks in strings now see the
same `Match` objects as an embedded `{ ... }` block. Reported by FCO, found
with nats.raku (#25914).
