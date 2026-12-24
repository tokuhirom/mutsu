# Operators answer `.reducer`

`&infix:<+>.reducer` is the routine `[+]` reduces with, such as
`&METAOP_REDUCE_LEFT`, chosen by the operator's associativity as in Rakudo. It
works for operators a program declares as well (#23540).
