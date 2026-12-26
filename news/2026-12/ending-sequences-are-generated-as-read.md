# A sequence with an end value is generated as it is read (#24400)

`(1, { $_ + 2 } ... 8).map(* + 1)[2]` ran forever, because the sequence misses its
end value and `.map` asked for all of it. Methods, `X`, `flat` and `|` now read
only the elements they need, as in Rakudo, and such a sequence is an ordinary
`Seq`.

The same change fixes silent wrong answers: `(0, |(1, { $_ + 2 } ... 5))` was
`(0 1)`, and `[+] |(1 ... 20000)` added only the first 10,001 elements.

`$*OUT.print` of an unread `gather` printed nothing, and now prints its elements.
