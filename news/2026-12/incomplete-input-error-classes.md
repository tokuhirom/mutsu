# Incomplete input raises the error classes rakudo does

Three kinds of incomplete or broken input now fail with rakudo's exception
classes (#19957). A REPL that reads the class of the error to decide whether
to wait for more lines now gets the right answer:

- **Unterminated string:** a double-quoted string that runs to the end of the
  source is an `X::Comp::FailGoal`, "couldn't find final '\"'". It used to be
  a generic `Confused`.
- **Heredoc without its terminator:** a heredoc such as `q:to/END/` whose
  terminator line never comes is an `X::Comp::AdHoc`, "Ending delimiter END
  not found". mutsu used to read `q:to` as a call of an undeclared routine.
- **Closure error inside a string:** when a closure inside a string fails to
  parse, its own error is reported, as rakudo parses it in place. For
  `"a { inside string" }"` that is "Two terms in a row", not an unterminated
  string.

REPL::LaTeX's `is-incomplete` relies on these classes. Its `t/01-basic`
now passes all 56 tests, as on rakudo.
