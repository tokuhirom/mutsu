# More `multi` signatures stay on the fast call path

A `multi` call whose winner the dispatch has already chosen and checked now
binds that winner on the light call path for any plain parameter type, with or
without a smiley: `Array:D`, `Date:D`, `Associative:D`, an enum, `Str:U`. Only
a fixed list of core types qualified before.

A literal parameter (`multi fib(0)`) is now one comparison in the family's
dispatch plan. It used to keep the whole family on the general dispatch.

- `multi f(Array:D $a, Int:D $n)`: 33,100 → 11,200 instructions per call.
- `multi f('x', Int:D $n)`: 39,400 → 11,500.
- `fib(20)` written with `multi fib(0)`, `multi fib(1)` and
  `multi fib(Int $n)`: 93 ms → 34 ms.
