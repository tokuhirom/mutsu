# A parameter keeps its container when the variable is bound to another one

`method m($h is raw) { $a := $b; $h = 5 }` called as `m($a)` wrote 5 to `$b`: the parameter had taken what says which container `$a` is bound to, not the container. The same went for `\h` and `|c` in a method, for `|c` and `**@h is raw` in a pointy block. A plain `sub` was right already.
