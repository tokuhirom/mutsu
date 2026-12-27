# `=finish` and Pod directives inside strings are text

- A line `=finish` inside a string, a word list, a comment or a `=begin code`
  block ended the program there. The parser now finds the line that ends a unit
  where it reads code, so the same text elsewhere is only text. An indented
  `=finish` line ends the unit too.
- `=begin pod` or `=for` at the start of a line of a string added a block to
  `$=pod`.
- `=finishx` was taken for `=finish`, and the rest of the program was dropped
  silently. It names a block now; `=finish x` is refused.
- `=for` without a name, `=end` alone, and lines like `=foo:x` in a Pod block are
  refused, as is Pod behind other code on its line (`say 1; =for x`).
- `say 1` without its `;` in front of a Pod block is "Two terms in a row across
  lines".
- Any identifier names a block: `=é`, `=_a`, `=foo'bar`.
