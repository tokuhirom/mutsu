# Code objects, signatures and matches describe themselves as Rakudo does

- A role that needs arguments is refused when it is mixed in without them
  (`5 but R` for `role R[::T]`); before, its parameters were left unset.
- `\(1) ~~ :($a, :$b)` binds the capture as a call would, and `.cando` accepts
  a pointy block whose optional parameter is left out.
- `$w.ACCEPTS(1)` of a `WhateverCode` is the call's own result, its
  `.assuming` is a `Block`, and its parameters have Rakudo's names.
- New: `Block.has-loop-phasers`, and `.has-phasers` of a `WhateverCode`.
- `$m[*-1]` of a match without captures is a `Failure`, `$m.invert` is empty,
  and `.^method_names` lists the methods in the order they are written.
- Error texts no longer show the internal name of a `my` class (#25600).
