# Errors of a sub-signature name the parameter

A value that a sub-signature cannot take now gives Rakudo's message: it names
the routine and each parameter on the way down, as in "Too few positionals
passed to 'f'; expected 2 arguments but got 1 in sub-signature or parameter
$x". `|` or `\` directly before a sigil or a bracket (`|($a, $b)`, `|@a`) is
refused as obsolete. `for ... -> (::T $a)` binds `T` in the loop's body, `->
\x ($a, $b)` unpacks its value, and `$_` in a `given` with a parameter is `Any`
where nothing set it.
