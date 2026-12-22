# `minpairs` and `maxpairs` compare the elements of any receiver

`.minpairs` and `.maxpairs` on a `Seq` or a `Range` answered one pair holding
the whole receiver (#23074). They now compare the values of the receiver's
`.pairs`, leave out undefined ones, and take Rakudo's optional comparator
(`@a.minpairs(-*)`, `@a.maxpairs(&infix:<leg>)`). The pairs of an `Array` or a
`Hash` are the live ones, so assigning to `.value` changes the element.
