# `$t = nqp::hash()` and `$t = nqp::atkey($h, 'k')` inside a loop run on the loop kernel

A loop that stores an object-valued nqp result into a plain `my $t`
(a fresh storage, a hash entry that is a string or an object, a missing
key) used to stay off the loop kernels: their lanes only held `Int`,
`Num`, `Str` and `Rat` values, so every iteration ran on the stepped path,
about 350 ns for `$t = nqp::atkey($h, 'k')` and 126 ns for
`$t = nqp::hash()`.

Such a scalar is now a *value slot* (ADR-9291 Amendment 3, D9 and D10)
when the loop names it nowhere else and makes no call: the kernel keeps
the last stored value in a lane, the exit stores it through the ordinary
store once, and a bail stores what the last finished iteration left before
the generic path reruns the iteration. The producer reuses the generic
op's answer (`atkey_in_bare_map`, the fresh `nqp::hash()` storage).
`MUTSU_KERNEL_NQP_OBJ=off` turns the nqp object, hash and bind ops of
ADR-9291 D7-D9 off in the kernels.

ADR-9291 §1.2 rows (release, per iteration): `$t = nqp::atkey($h, 'k')`
352 ns -> about 20 ns (rakudo 9-15 ns), `$t = nqp::hash()` 126 ns -> 31 ns
(rakudo 20 ns).
