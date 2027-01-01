# An `our sub` of a block calls the block's own routines

An `our` or exported sub in a block of a package body runs after the block has
ended, and could no longer call a `my sub` or match a `my token` declared beside
it: `module M { if 1 { my sub h { 5 }; our sub f { h() } } }; M::f()` died with
"Unknown function: h". It now keeps them, as it keeps the variables of the
block. This includes routines declared behind it, calls in a parameter's
default, in a closure, in a nested sub and in an `EVAL` (#25850).
