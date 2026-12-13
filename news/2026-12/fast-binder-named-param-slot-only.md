# A method's plain named parameter stays in its slot

The general fast binder (`call_compiled_method_fast_in_unit`) wrote every named parameter into the
method's env overlay by name on every call, while a plain positional one already stayed in its slot.
It also decided, per parameter and per call, whether to write it, with two name searches over the
parameters and the local slots.

A plain named scalar parameter (`:$k`, `:$k = 3`, not `is rw` / `is raw` / `is copy`) is now
treated like a plain positional one: it stays in its slot unless a by-name reader of the frame needs
it (`EVAL`, a nested routine, a token code block) or a class-body static of the same name is in the
env. That per-parameter decision depends only on the method and its compiled code, so it is
memoized on the def. It is checked against the code's address, as the frame plan is.

`for ^N { $t = $o.n($i) }` with `method n($a, :$k = 3) { $a + $k }` (callgrind, profiling build,
warm, slope 1,000 → 3,000): 14,123 → 13,139 Ir per iteration (−7.0%).
`t/routines/signature/fast-binder-named-param-slot-only.t` pins the ways a body can still reach the
parameter by name, and its read-only refusals, against rakudo.
