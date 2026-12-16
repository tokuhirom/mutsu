# `$x ** k` and `.sqrt` keep a loop native

A loop body with `$x ** 2` (an Int raised to a small constant power) or `.sqrt` used to fall off
the native loop kernel, because the kernel knew neither op, and was stepped one op at a time. The
kernel now computes `** k` for a constant exponent up to 30 as guarded multiplications (an
overflow leaves the kernel, so the result still becomes a big integer) and `.sqrt` as a machine
square root, the same results the built-in methods give.

`for ^$n { $s += ($_ - 3) ** 2; $t += ($_*$_+1).sqrt }` drops from about 2,200 to 44
instructions per iteration. This is stage E0 of ADR-22416 (Proposed).
