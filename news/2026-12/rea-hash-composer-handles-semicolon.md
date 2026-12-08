# Hash composers with `»`, `handles **` / `handles qw<...>`, `f(;x)` and `append` as a listop

Five more gaps found by the REA-only ecosystem sweep (ADR-20342):

- The hash-composer-vs-block scan treated the `.made` in `$<attr>».made` as an
  implicit-topic method call, so a brace body such as
  `make { type => Tag, attr => Hash.new($<attr>».made) }` became a Block.
  DOM::Tiny and Template::Anti failed ~100 test files on it with "expected
  Associative but got Block". A `»` before the dot now ends a term, exactly
  like the ASCII `>>`.
- `has $.obj handles **` (HyperWhatever) parses and delegates every unknown
  method (Inline::Lua, GPGME).
- `handles qw<...>` reads the quote-word list's names, also across lines
  (Do123).
- A leading `;` in an argument list now parses the argument that follows it:
  `ArrayHash.new(;$!multivalued)` passes `((), ($m,))` as in rakudo.
- `append` and `prepend` are list operators in expression position too, so
  `$c ?? append @a, $x !! [...]` (MinG) parses and appends `$x`; before,
  `(append @a, 3)` even evaluated to `([] 3)`.
