# Creating a WhateverCode copies no strings

Every closure literal of a callable kind (`WhateverCode`, `Method`,
`Submethod`) stored its kind's name in its captured env as a freshly allocated
`Str`, and a WhateverCode also copied its source text (`*.flat`) there for
`.raku`. Both ran on every creation -- once per construction for
`@!resources.map(*.flat)` in a constructor.

The source text now stays on the closure's compiled body, which
`SubData::whatever_code_repr` reads, and the kind's name is one shared `Str`
per thread. bench-ctor's JIT row dropped 1.6% and its allocation count 3%.
