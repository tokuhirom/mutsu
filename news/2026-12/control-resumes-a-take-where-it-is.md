# `.resume` of a `take` or `emit` goes on where it was

A `CONTROL` block that resumed a `CX::Take` or `CX::Emit` continued after the
loop or call the `take` was in, and the rest of it was lost:

```raku
{ for 1..2 { take 1; print "after " }; CONTROL { when CX::Take { print "take "; .resume } } }
# was  take
# now  take after take after
```

The handler now runs at the `take`, as it already did for `warn`. That holds in
loops, called routines and `.map` blocks, and `(take 5)` has its value after a
`.resume`.

- A `CONTROL` block outside a `gather` no longer sees the `take`s in it.
- `.rethrow` of a `CX::Take` or `CX::Emit` goes to the next handler out.
- A handler that resumes warnings no longer resumes a user-defined
  `X::Control` exception that it has no arm for (#23981).
