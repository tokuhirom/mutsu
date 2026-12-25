# Multis that switch on a type run in compiled bodies to their end

The specializing tier (ADR-23196) stopped in the middle of three shapes, and the interpreter ran the
rest of the call each time:

- `return do given $x { when Numeric:D { ... } when Whatever { ... } default { ... } }`, the body of
  many a `multi`. Each `when` is now one type test. When the compiled body cannot go on inside a
  clause, the interpreter continues from that clause and repeats no call.
- `my @values = f(...)` where `f` returns a `Seq`, such as the result of a `.map`.
- `$x.isa(Whatever)` on a plain number, string, Array or Hash.

A pair of multis that forward to each other by name, as `b-spline-basis` in Math::Splines does, goes
from 8.9 to 5.2 µs a call, and Anton Antonov's Quantile-regression benchmark from 7.9 to 7.5 s.

`[*] |$x` also gets back the time it lost on December 24th, when a reduction began to leave out the
named arguments a slip holds: the check is an instruction now, not a call.

Loading a module with an `is native` sub (NativeCall rebinds that sub's `$!do`) no longer turns off
the call cache of every imported `multi`.
