# A program's own `slip`, `sort`, `map`, `values`, ... is what a call reaches (#24347)

`(slip(|@a), 3)` with a `sub slip($x, $y)` of the program's own died with "Too
few positionals passed", and `my @b = values(@a), 3` ignored an own `values`
altogether. The compiler rewrites a call of `slip`, `sort`, `reverse`, `unique`,
`squish`, `map`, `values`, `pairs`, `kv` and `list` to hand out element
containers, and looked at the name only. It now asks whether the program
declares, binds or imports a routine of that name, before or after the call.

The same question for `WHAT(x)`, `HOW(x)`, ... and `dd` was answered wrongly
inside methods, attribute defaults, `EVAL` and map blocks; it no longer is.
