# `.map({ … }).sum` and friends stay in compiled method bodies

A hot method that maps or greps over a list and hands the result straight to an
array, `.sum`, `.elems` or `.join` no longer leaves its compiled body to do it.
This held for `my @c = @a.map(-> $v { … })` only; it now also holds for
`{ … $_ … }` blocks and WhateverCodes (`* + $x`), for `.grep`, and for the three
methods that use the list up. The block runs once per element with no closure
and no `Seq` made on the way. Blocks that call something, and elements that are
not plain numbers or strings, run as before.
