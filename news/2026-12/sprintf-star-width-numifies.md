# sprintf's `*` width and precision numify their argument

`sprintf('%-*.*s', $n, $n, $s)` with `$n` a `Str` such as `'6'` now pads and truncates to 6, as in
rakudo, instead of treating the width as 0, and a negative `*` width left-justifies instead of
trying to pad to 2**64 columns (#21852). LogP6's `%level{... length=N}` pattern names were empty
because of it.
