# Regexes: wrapped rules at every position, `@(&g)`, and `&e` in class bodies and `INIT`

Small differences from Rakudo (#24304):

- The wrapper of a rule called as `<g>` or `<&g>` runs at every position the rule is tried at. The scan skipped
  the positions where the body below the wrapper cannot start.
- `@(&g)` in a pattern takes a named regex; it matched nothing. A regex that closed over a variable keeps it
  there too.
- `.subst-mutate` matches once: a code block of its pattern ran twice.
- `&e` of a `my regex e` is the regex in a statement of a class body, and in an `INIT` or `CHECK` written in a
  routine, class or role; it was `Nil`.
