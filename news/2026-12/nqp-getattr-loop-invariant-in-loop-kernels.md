# Loop kernels read a loop-invariant `nqp::getattr` once per run

`$t = nqp::getattr($o, C, '$!a')` inside a loop kernel, where `$o` is a
variable the loop uses for nothing else, now runs once per kernel run when
nothing in the loop can change the attribute: no call, no attribute write,
no element store, no `:=`, and no nqp op other than `hash` / `atkey`. The
value it read stays in `$t` for the rest of the run, as every later read
would return it.

A loop that also writes the attribute (through any name) reads it each
iteration, as before.

The `nqp::getattr` row of the ADR-9291 bench went from 42 ns to 1.3 ns per
iteration (rakudo: 10.3 ns).
