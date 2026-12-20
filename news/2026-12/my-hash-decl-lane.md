# `my %h = k => v` declarations take a lane

A plain untyped `my %h` declared from a Pair or a finite list of Pairs with
`Str` keys now stores the new hash directly (`vm_decl_hash_lane.rs`), as
`my @x = <list>` already did (#19865). The general store ran the whole
associative cascade (Proxy and Seq handling, typed-container and QuantHash
probes, object-hash key rebuild, `Nil` decay, the env mirror under its
main-alias spelling) for a shape where all of it reduces to `coerce_to_hash`.

Typed hashes, object hashes, `is default`, a `Nil` value, a container value,
an allomorph or other non-`Str` key, a flat key/value list and a slot holding
a capture cell all keep the general store. Found in the `make` method of the
ADR-22739 trie fixture, which declares `my %children = $res.key => $res` per
loop iteration.
