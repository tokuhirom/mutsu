# Atomic writes show in earlier arguments; `\x = 5` never writes to `$x`

- `say $i, atomic-fetch-add($i, 3)` shows the written value for `$i`, as
  `say $x, ($x = 2)` does. The same goes for the other atomic routines, the `⚛`
  operators and `cas` (#24312).
- `sub f(\x) { x = 5 }` called with a value dies, also when an earlier call was
  given a variable `$x`. It used to write to that `$x` (#24313).
