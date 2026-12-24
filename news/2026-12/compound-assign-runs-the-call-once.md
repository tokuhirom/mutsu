# `call() += 1` runs the call once

`l() += 3`, `l()++`, `l()[0] += 1`, `$o.m .= uc` and `$o.m ~~ s/a/b/` called the
routine or method twice: once to read the value and once to store it. The call now
runs once, and the operator changes the container it returned, as in Rakudo
(#23584).

An element store through a variable bound to a `Proxy` (`$p[0] = 7`) now goes into
what the `Proxy` fetches; it was dropped before.
