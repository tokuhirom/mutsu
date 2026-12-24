# Metaoperators group, reduce and curry as rakudo's do

- A comparison under `Z` or `X` chains over three or more lists, and `**` and
  `=>` group to the right: `[Z<] (2,),(7,),(3,)` is `(False)`, and
  `(2,) Z** (3,) Z** (2,)` is `(512)`.
- `X` and `Z` over three or more operands read a `.map` or `.grep` operand
  instead of seeing an empty list.
- `infix:<+=>($x, 5)`, `&infix:<~=>` and the other assignment operators named
  as routines assign to their first argument.
- `[S+] 1, 2, 3` and `[\S+]` parse, and so does a type name before a
  metaoperator over a word infix (`Int Xorelse (5,)`).
- `(1, 2) X+ *`, `* Z *` and the like are WhateverCodes.
- `[..]`, `[but]` and `[does]` are refused at compile time with rakudo's
  message; `infix:<notandthen>(3, 5)` is `Empty`; `@a [R,]= @b` makes the
  two-element list; `>>.[1;0]` reads through a scalar element.
