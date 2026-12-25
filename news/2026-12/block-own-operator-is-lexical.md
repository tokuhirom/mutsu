# `my sub infix:<+>` in a block no longer changes the operator in the subs the block calls

An operator routine declared with a plain `sub` in a block was already lexical to
the block; one written `my sub` was not, and every sub or method the block called
used it as well (#24132). `my sub`, a routine body, an `if` branch that yields a
value and `postcircumfix:<[ ]>` now follow the same rule.

A reduction over such a routine calls it for one element and for none (`[+] 5`
dies on the argument count, as in Rakudo), and `[Z+]` and `[X+]` apply it.
