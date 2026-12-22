# 15 regex constructs rakudo parses (#22962, part 4)

More of the constructs kfly8 listed in #22962 now parse, and match as they
do in Rakudo 2026.11:

- An alias over any assertion: `<x=?before a>`, `<x=?{ 1 }>`, `<x=r a>`,
  `<x=y=alpha>`, plus `<.x=alpha>` (the same as `<x=alpha>`), `<.r a>` and
  an alias name with an apostrophe (`<x'y=alpha>`).
- Curly-quoted atoms that open with a closing quote: `’a’`, `”a”`, and
  `„a“`, which closes with `“`.
- Negated flag adverbs: `m:!i/a/` and `my regex r:!i { a }`.
- `m:x(2)(a)`: after an adverb, `(` is the delimiter.
- An embedded comment inside a code block (`/ a { #`( c ) 1 } b /`).
