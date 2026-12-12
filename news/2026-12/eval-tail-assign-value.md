# An EVAL ending in an assignment answers its value

`EVAL q[my $q; $q = 5]` now answers `5`. A unit whose last statement was a
plain assignment pushed no value, so the EVAL answered whatever `$_` held:
`$_ = 9; say EVAL q[$x = 5]` printed `9`, and inside a parse-time `BEGIN`
the same EVAL gave `(Any)`. The unit now reads the assigned variable back,
as a routine body's tail assignment does (#20797).
