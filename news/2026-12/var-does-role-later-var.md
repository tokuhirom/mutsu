# `$x.VAR does R` is seen by a later `$x.VAR`

After `my $x = 1; $x.VAR does R`, a later `$x.VAR` now answers the mixin
(`Scalar+{R}`, with R's methods), as Rakudo does. Before, the cached
mixin was not recognized as the variable's descriptor, so a plain `Scalar`
came back (#22367).
