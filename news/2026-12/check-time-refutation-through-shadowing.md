# A refuted call is judged against the declaration its scope sees

The CHECK-time refutation pass reports "Calling f(Str) will never work with
declared signature (Int $x)" before anything runs (#18874). It used to skip
every name declared more than once, so a nested `sub` of the same name let
the call run first and fail at run time:

```raku
say 1; sub f(Int $x) {}; { sub f(Str $x) {} }; f("a")   # printed 1, then died
```

Now each call is judged against the declaration its scope sees, as rakudo's
optimizer does:

- A `sub` in a nested block or routine body shadows the unit's `sub` for the
  calls after it in that scope, and is judged itself.
- A nested `sub` does not reach calls outside its scope, whether in a bare
  block, an `if` branch or a package.
- A nested declaration that comes after the call is not the one judged.
- Inner `multi` candidates join the outer ones where they are in scope.
- A method of the same name is no routine a call reaches.

Every case matches rakudo 2026.11.
