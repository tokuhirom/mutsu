# A module sub's `where` clause sees the module's lexicals when a default fills the parameter

An `our sub` whose parameter carries a `where` clause that calls one of the
module's own lexical subs died with `Unknown function` when the sub was called
from outside the module with that parameter left to its default:

```raku
module Q { sub h($x) { True }; our sub g($a where { h($a) } = 1) { "g $a" } }
say Q::g();   # rakudo and now mutsu: g 1
```

With fewer arguments than parameters, dispatch asks whether the user sub accepts
the call before running it. For a single (non-multi) sub that probe matched the
signature in the caller's package and compunit, so the clause, run against the
default value, could not resolve `h`. It is now matched in the sub's declaring
scope, as multi candidates already were.

This made AWS::Pricing's `t/02-cache.t` die at its first `service-offers` call
(`Str :$region where { $region ~~ ''|valid-region($region) } = ''`). Every
AWS::Pricing test file now matches rakudo (#20801).
