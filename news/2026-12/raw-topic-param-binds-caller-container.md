# A raw `$_` parameter binds the caller's container

A block whose own `$_` is an `is raw` parameter now binds the caller's
container, as a raw parameter of any other name does (ADR-19693 D1). The
single-`*` WhateverCode uses this form: `(* += 1)($x)`, `(*++)($x)` and
`(* =:= $x)($x)`. Before, the write went back to `$x` by name when the call
returned. The results are the same, but the copy at call exit is gone
(#19693).
