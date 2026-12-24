# `!$x` and native comparisons return a `Bool` from a sub

`sub f($x) { !$x }; say f(0)` printed `1`, and `sub f(int $x) { $x < 3 }` answered an `Int` too. Both
now return a `Bool`, also when the value goes through a variable, a string or `&&` (#23550). The wrong
value was in every release since v0.24.0 at the latest.
