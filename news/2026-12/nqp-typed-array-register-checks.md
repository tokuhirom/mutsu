NQP typed array writes now verify that the operation's register kind matches
the array's native element kind. `push_s` and `bindpos_s` also reject a runtime
`Int` where a native string is required. Numeric literals still work: the
compiler converts those at the call site, as Rakudo does.
String allomorphs also unbox through their string facet, and native integer
expressions are converted to strings at an NQP string operand site.

Regression coverage: `t/types/nqp-typed-push-register-checks.t`.
