# Loop kernels read a loop-invariant `nqp::atkey` once per run

`$t = nqp::atkey($h, 'k')` inside a loop kernel now runs once per kernel run
when the loop never stores into `$h` and nothing in it can change the hash
(the same conditions as a loop-invariant `nqp::getattr`: no call, no hash or
attribute write, no element store, no `:=`). The value stays in `$t` for the
rest of the run.

The `nqp::atkey` row of the ADR-9291 bench went from 18.7 ns to 2.0 ns per
iteration (rakudo: 9.2 ns).
