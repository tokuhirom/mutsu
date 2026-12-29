# `enum E <$a b>` declares `$a`

A key of an enum that is spelled like a scalar is that variable, as in Rakudo:
`enum E <$a b>; say $a.value` prints 0. It was refused as undeclared (#25190).
