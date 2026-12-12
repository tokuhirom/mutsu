# `True ~~ 1` matches

A `Bool` is an `Int` (0 or 1), and `Numeric.ACCEPTS` compares numerically, so
`True ~~ 1`, `False ~~ 0` and `True ~~ 1.0` are all True in rakudo. mutsu's
smartmatch had numeric arms for `Int`, `Num`, `Rat` and `Str` topics but none
for a `Bool` topic, which fell through to False. JS::Minify switches its
`strip_debug` mode with `given $strip_debug { when 1 { ... } }`, so its debug
lines were never stripped; all of its tests pass now (#21468).
