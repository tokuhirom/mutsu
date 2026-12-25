# Placeholder, parameter and candidate errors

- `{ my $foo; $^foo }` run in place is an `X::Redeclaration`, for `@^foo` and
  `$:foo` too, and `{ $^foo; my $foo }` is no longer refused.
- `sub f($?LINE)` is refused; it used to take the line number as a literal.
- A multi candidate is dropped on a named argument it does not take before it
  takes any argument apart, so the call dies with `X::Multi::NoMatch`.
- `callframe(1).code` names the routine that made the call when a closure called
  that routine, and the DEPRECATED report names the package of a sub declared in
  a closure.
