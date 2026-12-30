# `(1..3, 5)>>.Str` calls the method on the numbers of the Range

A hyper descends into the lists of its operand. A Range among them was taken as
one element, so the result was `("1 2 3", "5")`. It is now
`(("1", "2", "3"), "5")`, as in Rakudo. `-«(1..3, 2)` does the same.
