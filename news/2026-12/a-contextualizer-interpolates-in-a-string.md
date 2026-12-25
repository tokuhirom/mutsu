# `"$@a"` interpolates, and `my Int:D $x;` is refused before the run

- `$` before another sigiled term is the item contextualizer in a string, as it
  is outside one: `"$@a"`, `"$%h"`, `"$$x"`, `"$&f()"`, `"$@(1, 2)"`. They
  printed the first `$` and, for `$@a` and `$%h`, the whole name as text.
  `"$[1, 2]"` and `"$::name"` interpolate, too.
- A `$` that names nothing (`"cost $%"`, `qq{a$ }`, `<<a$ b>>`, `q:s{a$ b}`, a
  `qq` heredoc) is "Non-variable $ must be backslashed" in every quote that
  interpolates scalars. Only `"a$"` was refused, and the message now points at
  the `$`.
- A scalar of a definite type without an initializer (`my Int:D $x;`, also by
  `use variables :D`) is a compile error wherever it stands. It failed when the
  line was reached, so `if 0 { my Int:D $x }` and an uncalled sub passed.
- `my Int:D ($x, $y);`, `my Int:D $x = 5 if 0;`, `my Int:D() $x;` and a
  captured type (`my T:D $x`) need no initializer, and `my int $x` is not
  touched by `use variables :D`.
- `our Int:U $x` holds `Int`; it held a type object named `Int:U`.
