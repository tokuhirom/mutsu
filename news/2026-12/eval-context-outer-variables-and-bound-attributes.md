# `EVAL` with a caller's context sees every variable around the caller; a value-bound attribute stays unwritable

`EVAL $code, context => CALLER::` now sees the variables of the scopes around
the frame the context names, also those its code does not mention. So a string
`throws-like '$ran = 1; ...'` inside a `sub` or `subtest` reads and writes the
file's `$ran`; before, the variable was undeclared there (#25443). The snippet
also checks the declared type of the caller's variables: `$n = "a"` on a
`my Int $n` was accepted, or left the variable as `(Int)`.

An attribute bound to a value (`$!n := 7`, or a read-only parameter) has no
container, so `$o.n = 5` through its `is rw` accessor, an `is rw` method that
ends in it, `++`, `cas` and a binding to it are refused, as in Rakudo (#25441).
