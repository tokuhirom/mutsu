# `.map({ … }).sum` and friends stay in compiled method bodies

A hot method that maps or greps over a list and hands the result straight to an
array, `.sum`, `.elems`, `.max`, `.min`, `.join`, `[+]` or `[*]` no longer
leaves its compiled body to do it. This held for `my @c = @a.map(-> $v { … })`
only; it now also holds for `{ … $_ … }` blocks and WhateverCodes (`* + $x`) and
for `.grep`. The block runs once per element with no closure and no `Seq` made
on the way: `@a.map({ $_ + $x }).sum` over three elements went from 5.0 to
1.0 us a call. Blocks that call something, and elements that are not plain
numbers or strings, run as before.

`%%`, `!%%` and a prefix `-` run in compiled bodies as well, and a block that
uses its topic with `eq`, `ne`, `lt`, `le`, `gt`, `ge`, `leg`, `div`, `mod`,
`gcd` or `lcm` may keep `$_` in a slot, as one with `==` or `+` could.
