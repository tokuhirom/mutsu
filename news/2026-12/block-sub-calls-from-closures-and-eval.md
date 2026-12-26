# Calling a block's sub from a closure or an `EVAL` is cheaper

A `sub` declared in a block and called from a closure or an `EVAL` of that
block closes over the block's activation, and every such call took the general
call frame. It now runs on the light frame when its signature allows, linked to
the same activation. The check that refuses an `EVAL`'s impossible calls no
longer prints the signatures it compares, and a one-statement unit keeps no
second copy of its tree.

`"3!+4!".EVAL` in the loop of Anton's Brute-force benchmark costs 247k
instructions instead of 327k (#23291).
