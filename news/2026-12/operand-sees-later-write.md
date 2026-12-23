# A variable operand sees a write made by a later operand

`say $n, f()`, `$n + f()` and `g($n, ++$n)` pass `$n` as its container, as Rakudo does, so a write made while a later operand is evaluated is visible. mutsu used the value from the moment the operand was reached. This covers scalars, attributes and elements in calls, method calls, infix operators and `[...]` ([#23322](https://github.com/tokuhirom/mutsu/issues/23322)).
