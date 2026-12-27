# A warning in a `.map` or `do` block names the block

The place under a warning now names the frame that rakudo names (#24906):

- A warning from the block of `.map`, `.grep`, `.first` or `.sort`, or from a
  `do` block, says `in block  at FILE line N`. It said `in block <unit>`, or
  named the routine around the block.
- A warning from the expression of a `WhateverCode` (`my &f = * + Any; f(1)`)
  names the code that calls it and the line of that call, not a block.
- A warning from a `gather` names the program's file instead of `<main>`.

The `.backtrace` of an exception thrown in the block of a `.map`, `.grep`,
`.first` or `.sort` has a frame for that block, too.
