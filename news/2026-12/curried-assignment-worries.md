# Worries of curried assignments and logical operators match Rakudo

A useless `$x += *` or `$x R//= *` warns "Useless use of $x += * in sink
context", which it did only for a few spellings. Under `use fatal`, the worry
about a `WhateverCode` in front of `&&` or `||` is thrown as
`X::Whatever::ShortCircuit`, and the one about a curried left side of `~~` as
`X::WhateverCode::SmartMatch::LHS`.

A `*` beside an infix under the `S` metaoperator now primes everywhere:
`(1 Sxx *)(2)` and `(5 S~~ *.succ)(4)`.

`Range.int-bounds` has no answer for a user-defined `Real` endpoint whose
`.Int` is a `Failure`; it no longer lets that `Failure` escape.
