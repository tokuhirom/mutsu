# The MOP macros compile to a dedicated op

`.WHAT`, `.HOW`, `.WHO`, `.WHERE`, `.VAR`, `.REPR` and `.DEFINITE`, written as
a plain identifier call with no arguments, now compile to `OpCode::MopMacro`
instead of a method call (ADR-22082). This is what Rakudo does: the answer
comes from the value alone, so a user `method WHAT` is not called and a
junction is not autothreaded. `.VAR` still decides at run time whether its
operand is a container, so `g().VAR` of an `is rw` routine stays `Scalar`.

Every other form of the call is now ordinary dispatch. A quoted or dynamic
name, a qualified name, a hyper call, `.^find_method` and `callsame` reach a
user method of the name first and `Mu`'s method otherwise. `Mu` gained the
`WHAT`, `HOW` and `VAR` rows, so `Mu.^can('WHAT')` is true and
`C.new.Mu::WHAT` gives `(C)` instead of `(Mu)`.

The refused forms are compile-time errors, as in Rakudo: `5.WHAT(1)` is
`X::Syntax::Argument::MOPMacro`, and `5.?WHAT` is "Cannot use .? on a
non-identifier method call".

The run-time name tests for these methods are gone: the five arms in the
by-name dispatch, the `skip_pseudo_method_native` flag for quoted calls and
ADR-15829's guarded lane. `method-rows-report.py --arms` now reports no arm
naming a built-in method, which is ADR-21132 D6's first close condition.
