# Streaming stages over an infinite gather no longer hang

`(gather { take $_ for 1..* }).map({ ($_, $_) }).flat.head(4)` never returned,
and neither did `.skip`, `.pairs` or `.rotor` on an infinite gather or on a
`.map` over one. These stages only streamed over sources that report lazy, and
a gather does not, so the call forced the whole gather first (#22017). They
now pull a gather on demand, as `.map` and `.grep` already did. A stage over a
finite gather still reports `.is-lazy` as `False`, matching Rakudo.
