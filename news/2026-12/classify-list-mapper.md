# `classify` and `categorize` take any list as the mapper

`(0, 1).classify((1, 2).map({ 'a' }).List)`, and the same with a Seq, a Range or
an endless list, now index the mapper by each element. Before, every element
went into one bucket under `Nil`. A miss in a List gives the key `Nil`, as in
Rakudo; a miss in an Array still gives `Any`.

`===` no longer says that a List made by `.map(...).List` is another List with
equal elements (#23680).
