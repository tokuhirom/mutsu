# A Failure with a role mixed in stays a Failure

Mixing a role into a Failure (`"x".Int but R`, `$f does R`) reblesses it into
the mixin type `Failure+{R}`, which inherits from `Failure`. mutsu's Failure
checks compared the instance's class name with `Failure`, so such a value read
as defined and true, `with` kept it, `//` did not fall back past it, and it no
longer threw when sunk. CSS::Properties relies on this: a declaration whose
coercer fails on a unit-carrying value is dropped by a `with`, and mutsu kept
it and then died serializing it (#20043).

Every Failure identity check now goes through one helper,
`value::failure_class::is_failure_class`. It accepts `Failure` and every class
registered with a Failure parent: a mixin type, or a declared `class F is
Failure`. A bare `X does R;` statement is not sunk, as on rakudo, so mixing a
role into a stored Failure does not throw it; a parenthesized `(X does R);`
still does. All 25 CSS::Properties test files now pass, as they do on rakudo.
