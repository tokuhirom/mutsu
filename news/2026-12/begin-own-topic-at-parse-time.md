# A top-level BEGIN has its own `$_`

A top-level `BEGIN` of the program now runs with its own `$_`: a fresh
container in its static state, as on rakudo. It runs at parse time even when
it reads or writes `$_`, which used to keep it in the BEGIN-time prologue
(ADR-20414).

The prologue ran such a `BEGIN` in the unit's frame, so a write to `$_` there
leaked into the unit's run-time topic:

```raku
BEGIN $_ = 5;
say $_;          # rakudo: (Any); mutsu printed 5, now (Any)
```
