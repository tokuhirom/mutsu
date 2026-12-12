# `.list` on a `.map` Seq stays lazy, so `for` interleaves with the callback

`for (1..3).map({ print "m$_ " }).list { print "b$_ " }` ran the whole `.map`
before the first iteration (`m1 m2 m3 b1 b2 b3`), while rakudo interleaves
(`m1 b1 m2 b2 m3 b3`) because `Seq.list` is a List that reifies from the Seq's
iterator as it is read. An explicit `.list` on a not-yet-run `.map`/`.grep`
Seq now moves its source into a fresh cached List, as a gather's `.list`
already did (`SeqBody::take_map_grep_as_list`). A `for` over such a List pulls
it a prefix at a time through the body itself, so the callback and the body
interleave, a `last` leaves the rest unmapped, and the List keeps every element
for a later read (#21063).
