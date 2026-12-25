# A list method on an unread `.map` no longer runs the whole block first

`(1..3).map({ say "make $_"; $_ }).unique.map({ say "use $_" }).sink` ran the
first block for every element before the second one started. The blocks take
turns now, as in Rakudo, so `last` in a loop over `.map({...}).kv` stops the
block too. This covers `.flat`, `.lazy`, `.skip`, `.rotor`, `.batch`, `.unique`,
`.squish`, `.repeated`, `.produce`, `.kv`, `.pairs`, `.antipairs` and `.keys` on a
`.map` or `.grep` that nothing has read yet.

The result of these methods on a `gather` is a proper `Seq` as well: reading it
twice dies with `X::Seq::Consumed`.

`.split` of a live Supply (`$supplier.Supply.split("a")`) emits its parts again.
It had stopped with an exception.
