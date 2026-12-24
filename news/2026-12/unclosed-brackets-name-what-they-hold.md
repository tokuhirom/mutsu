# An unclosed bracket is reported as one

- A program that ends inside a bracket or a quote gets Rakudo's
  `X::Comp::FailGoal`: `f(1, 2` is "Unable to parse expression in argument
  list; couldn't find final ')' (corresponding starter was at line 1)". The
  same holds for parentheses, `[...]`, subscripts, `$(...)`, `<...>`, `«...»`,
  `'...'` and the value of a colonpair. Before, most of them were a generic
  "Confused" with a list of what the parser expected.
- The bracket named is the innermost one left open, with the line it is on.
  A wrong closer counts too: `(1, 2]`.
- `(1 2)`, `@a[1 2]` and `%h{1 2}` are "Two terms in a row", and a signature
  that never ends is a "Malformed parameter".
