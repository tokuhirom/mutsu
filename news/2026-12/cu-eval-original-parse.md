# An `EVAL`'s `$*CU` comes from its own parse

A string `EVAL`'s compile-time `$*CU` is now converted from the parser tree its
own parse produced, as the program's and a module's already are. Besides
saving the second parse, this fixes `$*CU` for an `EVAL` that uses an operator
its caller declared: the source re-parse did not know it, and a CHECK phaser
reading `$*CU` died with "Dynamic variable $*CU not found" (ADR-17558 §7.24,
#17558).
