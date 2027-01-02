# `.kv.map(-> $i, &f { @c[$i] * f($x) })` runs without a call frame

A `.map` block of several parameters that uses a captured array's or hash's
element as an operand and also calls a code value took the general closure
call, about four times as expensive as the same block without the element. The
check that keeps blocks ending a branch in an element (`$a ?? @c[$a] !! 0`,
whose container is handed out) away from the short path now tells such an
element from one that a later operator consumes.
