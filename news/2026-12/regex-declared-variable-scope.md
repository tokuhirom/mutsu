# Variables that a regex declares

- `/ :my $x = 1; … /` declares `$x` in the block around the regex, as in
  Rakudo. In a sub, `$x` after the match was a variable from further out, or an
  undeclared one.
- The variable keeps its value after every way to match: `m:g//`, `m:2nd//`,
  `m:ov//`, `s///`, `S///`, `.match(:g)`, `.comb`, `.split`, `.subst`,
  `.contains`, `.grep`, `when`, and a regex that is passed to another sub.
- `:my Int $x;` without a value holds `Int` rather than `Nil`.
- Writes of a regex's code blocks to `@`, `%` and hyphenated variables reach
  the variable after a method call that matched.
