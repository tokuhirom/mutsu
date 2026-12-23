# `@a ~~ Array:D` is remembered per container kind

A type test of a plain array, list or hash against a core type ran the whole
smartmatch protocol each time. The answer is now remembered for the
container's kind, as it already was for `Int`, `Str` and other scalars.
