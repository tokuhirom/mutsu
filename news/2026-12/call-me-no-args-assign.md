# `$obj() = v` assigns through `CALL-ME` with no call arguments

`$obj(args) = v` already called the object's `CALL-ME` and wrote into what it
returned (#21252), but the zero-argument spelling `$d() = 7` still died with
"Cannot modify an immutable D": with no call arguments, the lowered
assignment had the same shape as an expression assignment such as
`(1 + $x) = 3`, so the compiler kept it on the expression-value path.

The front ends that lower a call target (`$c() = v`, `$c() op= v`) now mark
the write as a call, and the compiler emits `AssignCallOnValue` for it, so an
`is rw` `CALL-ME`, a returned `Proxy` and a zero-argument rw sub held in a
scalar are all assigned through, as in rakudo (#21349).
