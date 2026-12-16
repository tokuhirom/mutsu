# The MOP macros compile to a dedicated op

`.WHAT`, `.HOW`, `.WHO`, `.WHERE`, `.REPR` and `.DEFINITE`, written as a plain
identifier call with no arguments, now compile to `OpCode::MopMacro` instead
of a method call (ADR-22082). This is what Rakudo does: the answer comes from
the value alone, so a user `method WHAT` is not called and a junction is not
autothreaded. A `Proxy` operand is FETCHed for every one of them, as in
Rakudo (`.HOW`, `.REPR`, `.WHERE` and `.DEFINITE` used to describe the Proxy
itself).

Every other form of the call is now ordinary dispatch. A quoted or dynamic
name, a qualified name, a hyper call, `.^find_method` and `callsame` reach a
user method of the name first and `Mu`'s method otherwise. `Mu` gained
`WHAT`, `HOW`, `WHO`, `WHY` and `VAR` rows, so `Mu.^can('WHAT')` is true,
`.^find_method('WHAT')(5)` gives `(Int)`, `(C.new,)».WHAT` calls a class's own
`method WHAT`, and `C.new.Mu::WHAT` gives `(C)` instead of `(Mu)`.

The refused forms are compile-time errors, as in Rakudo: `5.WHAT(1)` is
`X::Syntax::Argument::MOPMacro`, and `5.?WHAT` is "Cannot use .? on a
non-identifier method call". This covers `.VAR` too.

The run-time name tests for these six methods are gone: the `WHAT`, `HOW`,
`WHO` and `WHY` arms of the by-name dispatch, their entries in the
"never a user method" lists and the custom-HOW exclusion list, and the
`.WHAT`/`.HOW` half of ADR-15829's guarded lane. `.VAR` keeps its arm and its
quoted-call skip until its own op lands (ADR-22082 D2), so
`method-rows-report.py --arms` reports that one arm.
