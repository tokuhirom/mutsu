# `fail` in CATCH leaves its routine when the throw came from a map block

```raku
sub thrower { die "x" }
sub f { (1,).map({ thrower() }).eager; True; CATCH { default { fail $_ } } }
say f().^name;   # Failure (was Bool)
```

A CATCH handler runs at the throw site (ADR-0072), so its `fail` starts
inside `thrower`. A `return` there is stamped with the routine that installed
the handler, but a `fail` was not, so `thrower` took it as its own `fail` and
returned the Failure. The map collected it, and `f` ran on past its CATCH
and returned `True` (#21733).

A `fail` raised by a handler is now stamped with that routine too.
OpenAPI::Schema::Validate's `validate` (`--> True` with
`CATCH { when X::...::Failed { fail $_ } }`) returned True for invalid
arrays because the item checks run inside a `map`.
