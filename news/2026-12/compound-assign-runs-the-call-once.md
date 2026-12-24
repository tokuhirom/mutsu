# `call() += 1` runs the call once

`l() += 3`, `l()++`, `l()[0] += 1`, `$o.m .= uc` and `$o.m ~~ s/a/b/` called the
routine or method twice: once to read the value and once to store it. The call now
runs once, and the operator changes the container it returned, as in Rakudo
(#23584).

An element store through a variable bound to a `Proxy` (`$p[0] = 7`) now goes into
what the `Proxy` fetches; it was dropped before.

An `is rw` accessor of a `$` attribute that holds an Array or a Hash now hands out the
attribute's own Scalar: `my $t := $o.x; $t = 5` replaces the Array instead of being
refused. `@a[1.5]++` steps element 1; it did nothing before.
