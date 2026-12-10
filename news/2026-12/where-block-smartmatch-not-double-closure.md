# `where {*.all ~~ T}` is a smartmatch, not a double closure

A `where { ... }` block that starts with a WhateverCode is rejected as a
"Malformed double closure", because the block would only wrap a closure.
mutsu decided this by following the left operand of every binary operator
to a leading `*`. A smartmatch does not curry a WhateverCode on its left,
though: in `{ *.all ~~ Int }` the `*.all` is a closure of its own, and the
block's statement is a smartmatch. rakudo compiles it, with a warning, and
mutsu refused it. Only a bare `*` on the left of `~~` makes the block a
WhateverCode now. `!~~`, which does curry, is unchanged.

LLVM, from the REA-only sweep (#20342), now loads. It writes
`method new(@entries where {*.all ~~ LLVM::ValueMetadataEntry})`.
