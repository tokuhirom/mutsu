# `$x or return $y` costs what the statement does

`return` in term position (`$x or return False`, `$x // return`, `$c ?? 1 !! return 2`) was compiled
as a call of a routine named `return`: two failed routine lookups by name and an exception built from
scratch on every return. It now compiles to the same opcode as the `return` statement, 2.3 µs down to
0.27 µs per call of a small sub (local profiling build, best of 3).

Such a `return` in a pointy block that no routine encloses now throws `X::ControlFlow::Return`, as the
statement form and rakudo do. It used to return from the block.
