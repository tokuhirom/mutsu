# `&cas`, `&atomic-fetch-inc` and the other atomics are code objects

Rakudo's atomic routines, `cas` and `full-barrier` can be taken as `&name`
values. In mutsu they were callable only by name (#20164):

```raku
my atomicint $x = 1;
say &atomic-fetch-inc($x), " ", $x;    # 1 2
my $y = 7;
say &cas($y, 7, 9), " ", $y;           # 7 9
say &cas($y, -> $v { $v * 2 });        # 18
```

Following ADR-20164 and the maintainer's decision on #20164, each is now a
compiled setting sub. It takes an `is rw` target bound to the caller's
container, and its body calls the builtin of the same name. So the call, the
write-back to the container and both forms of `cas` behave as rakudo's do.

A call written as `&cas(...)` reaches the same sub. A routine of that name the
program declares still takes precedence.

`cas` with a wrong number of arguments now fails as on rakudo ("Too few
positionals passed; expected 2 or 3 arguments but got 1") instead of `Unknown
function`.

Rakudo declares each of these routines as a proto with several candidates, so
`.signature` and `.candidates` still differ: that is divergence C19, until
#20221.
