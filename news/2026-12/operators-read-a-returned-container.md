# Operators read the value of a container a closure returned

With `my $x = (1,2,3); my &f = { $x }`, `f()` hands back the variable's
container. Set operators, `~~`, `cmp`, `eq`, `x`, `%%`, `+&`, `+^`, `[+]` and
numeric routines such as `abs(f())` now work on the value it holds. Before,
they took the container for an item, so `f() (|) 1` had 2 elements instead
of 3, or failed on a Buf (#24116).

The subset operators also flatten nested Lists in an operand, as `(|)` and
`.Set` do: `(1,(2,3)) (<=) (1,2,3)` is True.
