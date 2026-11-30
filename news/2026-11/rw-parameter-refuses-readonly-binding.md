# An `is rw` parameter refuses a variable bound to a value or a readonly alias

A `$` variable bound to a value (`my $i := 5`), bound to a readonly parameter
(`my $y := $x`), or declared as a pointy `for` parameter (`for @a -> $x`) has
no container. rakudo's binder therefore refuses it for an `is rw` parameter
with `X::Parameter::RW`, and a multi candidate with an `is rw` parameter does
not match it. The same holds for an `is raw` parameter that received a value.

mutsu accepted all of these. On the light sub path it went further and boxed
the binding into a cell, so `inc($i)` turned the immutable `5` into `6`
(#19694).

The fix decides the question at the call site, from the caller's own slot, as
ADR-19693 D2 lays out:
- `WrapVarRef` hands on the value instead of the variable, using the same
  verdict the assignment check reaches for that name;
- the call's arg-source decode drops the source.

The callee then sees exactly what rakudo's binder sees: a value with no
container.

`t/vm/binding/rw-arg-container-semantics.t` pins rakudo 2026.11's answers for
41 rw/readonly argument cases. This is stage 1 of ADR-19693.
