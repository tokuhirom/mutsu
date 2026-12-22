# More constructs rakudo parses (#22962, part 6)

More of the constructs kfly8 listed in #22962 now parse, and run as they do in
Rakudo 2026.11:

- A postfix after an unspace: `$x\ ²`, `$x\ i`, `$x\ ⟨1⟩` (a declared
  postcircumfix) and `$x\ms` (a declared postfix right after the backslash).
- A class-qualified method on the topic: `.Int::abs`.
- A named anonymous regex as a term: `anon token a { a }`, `token :: { a }`
  (the name is not yet kept on the Regex).
- `:&infix:<+>`, a pair of the operator's name and routine.
