# A sub is one object before and after its declaration

A scope declares its subs when it is entered, so code above a declaration can
already use the sub. The declaration then made a second object: a wrapper put
on with `&f.wrap(...)` was lost, `state` variables started again, and
`&f === &f` was false across it. All three now hold, in blocks, routines, loop
bodies, class bodies and an `EVAL`.

Also fixed:

- `@blocks».()` after a loop over `@blocks` died with "No such method
  'CALL-ME'".
- A sub that reads `constant $x` reads that constant also while the block that
  calls it has a `my $x`, and a sub that writes `my $x` can do so while its
  caller has a `constant $x`.
- `my $x := 3; sub g { $x := my $ = 5 }; g; $x = 6` assigns to the new
  container.
- `EVAL 'sub f { ... }'` no longer gives the caller's own `&f` a new identity.
