# An `is copy` parameter no longer writes a captured outer variable

`my $n = 0; sub h { $n }; sub a($n is copy) { $n = 7 }; a(1)` left the outer
`$n` at 7. A parameter that nothing reads by name lives only in its slot and
has no env entry of its own, so the env entry under its name is the outer
`$n`. Two writes went to that entry. An assignment's "lazy sync"
adopted the outer cell into the slot and wrote through it. The by-name store
of `++`/`--`/`OP=` wrote it directly. Both now leave a slot-only local's
env entry alone.

This made List::Utils' `permute` loop forever: its odometer helper's
`$n div= $i` reset the caller's `$n++` counter. `t/02-permute.t` now passes.
