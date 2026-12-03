# `cmp` between a number and a Block is an ambiguous call, as on rakudo

Rakudo's `infix:<cmp>` has candidates for a `Real:D` on either side and for a
`Code:D` on either side. A number compared with a Block, a Sub or a
WhateverCode binds one of each equally well, so rakudo reports
`X::Multi::Ambiguous`. `min`, `max` and `minmax` compare with `cmp`, so a
Block among their values raises the same error. mutsu answered an `Order`,
and `min { $_ }, 3, 1, 2` returned the Block (#20147).

```raku
say 3 cmp { $_ };
# Ambiguous call to 'infix:<cmp>(Int, Block)'; these signatures all match:
#   (Real:D $a, \b) from SETTING::src/core.c/Order.rakumod line 19
#   (\a, Code:D $b) from SETTING::src/core.c/Order.rakumod line 67
#   (\a, \b) from SETTING::src/core.c/Order.rakumod line 14
```

That is the only pair of `infix:<cmp>` candidates that ties. `cmp` itself,
the `min`/`max`/`minmax` listops and the infix `min`/`max` share one check for
it, each naming the operands in the order rakudo's own call does, and the message
names the candidates from rakudo's own declarations. A string against a Block
still compares (`'a' cmp { $_ }` is `More`).
