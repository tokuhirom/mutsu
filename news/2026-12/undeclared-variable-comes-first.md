# An undeclared variable is reported ahead of the errors behind it

Rakudo stops at an undeclared variable as it reads it. mutsu parsed on, so
`my $y = $zz + ;` said "Missing required term after infix" and nothing of
`$zz`, and `say $zz; self.foo` complained about `self`. The variable is
reported now, also when it stands in the statement that does not parse (#25039).

- The report of a `BEGIN` or a `constant` that dies has its "Exception
  details": the routines the exception came through, or the place of the
  initializer.
- `constant x = do { say 1; &foo }` with no `foo` is refused before any of it
  runs, with the same report as `constant x = &foo`.
- A syntax error in the body of a `proto` is an error; the body was skipped.
- `$^b +`, `%h<a> +` and `$*OUT +` miss a term after an infix, not one after a
  prefix.
