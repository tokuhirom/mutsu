# A loop over `int` variables runs in the loop kernel

A `while` loop over native `int` variables was about 85 times slower than the same loop over plain
`my $i`, because only the plain one ran natively. The loop kernel (ADR-19288 D5) compiles a loop of
closed Int/Num arithmetic to machine code, but its region scan accepted only the generic `Add` /
`Sub` / `Mul` ops and stores into untyped slots. `int` arithmetic compiles to `NativeIntArithmetic`,
and every store goes into an `int`-typed slot, so the kernel declined it and each iteration went
back through the interpreter, re-entering the condition and body ranges one by one.

The kernel now accepts signed `int` `+`, `-` and `*` (wrapping at 64 bits, as `nqp_native::add_i`
and kin do) and stores into a carried `int` / `int64` slot. Narrow and unsigned widths (`int8`,
`uint`, ...) still wrap on the generic path.

`sub go() { my int $i = 0; my int $n = 30_000_000; while $i < $n { $i = $i + 1 }; $i }` (release,
4-core container): 2.6 s → 0.03 s, about 86 ns → under 1 ns per iteration. Rakudo 2026.11 takes
about 13 ns per iteration on the same box. `t/control/loop-kernel-int-slots.t` covers the wrap at
64 bits, the narrow width that must still wrap at 8 bits, and a non-Int store that must still fail.
Refs #8819.
