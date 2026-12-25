# `.WHY` without documentation says so

`say A.WHY` for a class `A` without documentation printed `Nil`. It is "Sorry, no documentation is
attached to A." now, with a link for a core type. The object is a `Nil` with a role mixed in, as in
rakudo, so `A.WHY // ...` and `if A.WHY` work as before. `.WHY` of an enum value is the
documentation of its enum; it was `Nil`.

- `Nil but R` is a `Nil`: it matches `Nil` and a `multi` candidate for it, passes the return type of
  a routine, and answers a method that neither has with `Nil`.
- `$x.foo = 3` where `$x` is a value with a role and has no `foo` dies with `X::Method::NotFound`,
  not with an internal error.
