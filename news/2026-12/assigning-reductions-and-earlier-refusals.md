# `[+=] $a, $b` works, and more mistakes are refused before the run

A reduction with an assigning operator (`[+=] $a, $b`, `[min=]`, `[R-=]`) was a
syntax error; it now writes its variables like rakudo.

`multi f { }; sub f { }` and the other mixtures of `sub`, `multi` and `proto`
in one scope, and `next B` without a label `B` in sight, are refused before the
program runs. `:$0` is a syntax error. Errors about `$!x`, `self` and the
parameters of a signature point at the place in the source.
