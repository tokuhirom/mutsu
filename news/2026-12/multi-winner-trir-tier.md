# A chosen multi winner runs its body on the typed tier

A `multi` candidate never got a TRIR chunk, so even when the keyed cache had already chosen the
winner from the argument types, its body ran through the positional light bind, while an `only`
sub with the same body ran its TRIR chunk at about half the cost.

A candidate's chunk is now compiled into a separate `multi_trir` slot (ADR-18580 Amendment 1), which
no by-name TRIR path reads, and only the multi call that chose the winner runs it. The
multi-dispatch frame and the samewith context are still pushed around the call whenever any code
in the program names a redispatch routine (`callsame`, `nextsame`, `samewith` and kin), because a
routine the candidate calls can redispatch through them too. `MUTSU_MULTI_TRIR=off` restores the
light bind.

`$acc += f($i, 1.5e0)` with `multi sub f(Int:D $k, Numeric:D $x)`, instructions per call: 9,001 ->
7,371 with the frames, 6,453 without (`only sub`: 3,898). With a `{*}` proto: 9,273 -> 7,639 /
6,745 (#22600).
