# `.VAR` of a call or an element compiles to the MOP macro op

`.VAR` written on an operand that is not a variable, such as `g().VAR`,
`@a.head.VAR`, `self.a.VAR` or `$(1, 2).VAR`, now compiles to
`OpCode::MopMacro` like the other MOP macros (ADR-22082). It answers the
container the operand produced (`Scalar` for an `is rw` routine's return, an
element or an item), the value itself otherwise, and a `Proxy` without
FETCHing it. A user `method VAR` is reached only by the quoted call
`$o."VAR"()`, as in Rakudo.

With that, the last run-time name test for a MOP macro is gone from method
dispatch: the `VAR` arm of the by-name dispatch, the quoted-call skip flag
and ADR-15829's pseudo-method lane. `method-rows-report.py --arms` reports 0.
