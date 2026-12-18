# EVAL's compile no longer copies the compiler for a retry it cannot take

Compiling a unit kept a full copy of the compiler in case the unit needed its second pass
(a literal folded before a user operator declaration or a module `use`, or a `use` nested in a
block). A unit with no `use`, no routine declaration and no operator-named variable can never
take that pass, so a small unit now skips the copy. `$*RAKU`/`$*PERL` are also no longer
rewritten when the unit's language revision is the one they already report. The arithmetic
`EVAL` of #22586 went from 548k to 535k instructions per call.
