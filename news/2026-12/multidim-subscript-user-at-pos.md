# Multi-dim subscripts go through a user class's own `AT-POS`

`r[1;2]` on an object whose class (or punned role) declares
`method AT-POS($p, $q?)` read `Nil`, and `r[*;1]` / `r[0;*]` answered the
object itself: the multi-dim read handed such an instance to the container
walker, which cannot see a user object's storage. It now takes the same
`AT-POS`-driven read as a role-punned mixin, so `r[1;2]` is `r.AT-POS(1, 2)`
and a slice dimension expands against the selected axis. Dan's `DataFrame`
slices (`df[0;1]`, `df[*;1]`, `[+] df[*;*]`) now match rakudo (#21477).
