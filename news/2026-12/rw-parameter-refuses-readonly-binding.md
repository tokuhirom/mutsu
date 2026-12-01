# A variable bound to a value reaches a callee as a value

A `$` variable bound to a value (`my $i := 5`), bound to a readonly parameter
(`my $y := $x`), or declared as a pointy `for` parameter (`for @a -> $x`) has
no container. rakudo's binder therefore refuses it for an `is rw` parameter
with `X::Parameter::RW`, and a multi candidate with an `is rw` parameter does
not match it (#19694).

#19713 made the binders refuse such a source. One case was still left:
`WrapVarRef` passed the binding itself, so a direct multi call (`minc($i)`,
not from inside a closure) selected the `is rw` candidate and then died with
`X::Parameter::RW` instead of `X::Multi::NoMatch`. `WrapVarRef` now hands on
the value when the caller's slot has no container. It uses the same verdict
that the assignment check reaches for that name. The callee then sees what
rakudo's binder sees: a value.

`t/vm/binding/rw-arg-container-semantics.t` pins rakudo 2026.11's answers for
41 rw/readonly argument cases: writes during the call, after a `die`, from a
closure and from a thread; relays through `is raw`, sigilless, `|c` and
`*@a is raw`; named, element, method, pointy, proto, `callsame` and wrapper
calls; type constraints, natives and `Proxy`; and every readonly source. This
is stage 1 of ADR-19693.
