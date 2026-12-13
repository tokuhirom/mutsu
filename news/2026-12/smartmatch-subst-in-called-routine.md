# `s///` inside a routine no longer hijacks the caller's smartmatch

`"a" ~~ g("b")`, where `g` ran `s/x// with $s` (or a `tr///` on `$_`), returned
`g`'s value instead of `False`: the callee's substitution was taken for the
smartmatch's own right-side `s///`. An `s///`/`tr///` now counts as the
smartmatch's RHS only in the routine that runs the smartmatch. This fixes
Smack's `t/middleware/conditional-get.t` (#21988).
