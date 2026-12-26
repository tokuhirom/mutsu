# `||`, `&&`, `|` and `&` in a declaration inside a regex

`/ :my $x = $a || $b; … /` was a syntax error, "Unrecognized regex metacharacter
;": the operator was read as a separator of the regex's branches. The same held
for `&&`, `|`, `&` and for a code variable (`:my $f = &foo;`).
