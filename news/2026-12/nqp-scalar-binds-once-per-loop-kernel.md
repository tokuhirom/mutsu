# `$t := $u` and `$t := 5` inside a loop run once per loop-kernel run

A loop whose body rebinds a scalar to another local (`$t := $u`) or to a
constant (`$t := 5`) used to stay off the loop kernels: each iteration ran
the bind on the stepped path, about 100 ns for `$t := $u` and 60 ns for
`$t := 5` (rakudo: about 2 ns).

Loop kernels now take both binds the way they take `$t := @a` (ADR-9291
D7): the bind runs once per kernel run, at its place in the first
iteration that reaches it, when the loop names neither slot anywhere else,
binds each target once and makes no call. Running such a bind again would
leave the same state, so skipping the repeats changes nothing observable;
a bail reruns its iteration, and the bind with it, on the generic path.

ADR-9291 §1.2 rows (release, per iteration): `$t := $u` 103 ns -> 1.0 ns,
`$t := 5` 59 ns -> 0.8 ns.
