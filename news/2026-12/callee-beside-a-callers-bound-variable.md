# A caller's `my $z := …` no longer reaches the callee's `$z`

- A routine that closes over the file's or its module's `$z` works on that
  variable when a caller has bound a variable of the same name with `:=`.
  - `my $r := $z; $r = 5` in the routine wrote to the variable that the caller's
    `$z` was bound to.
  - An assignment to `$z`, or passing it to an `is rw` or raw parameter, died
    with "Cannot modify an immutable Int" when the program has a symbolic lookup
    such as `CALLER::MY::('\z')`.
- A closure that binds a captured variable (`my &c = { my $r := $z; $r = 5 }`)
  no longer writes to a variable of the same name in the routine that calls it.
