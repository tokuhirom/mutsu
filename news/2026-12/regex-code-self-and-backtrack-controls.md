# Code in a grammar rule sees the right `self`

- A `:my $x = self.h;` or `:my $*x = $!n;` in a rule calls the grammar's
  methods and reads its attributes. It used to get `Nil`, or a compile error
  for the attribute (#23986).
- `self.pos` in a rule's block, assertion, call argument or `$(...)` is where
  the rule was entered, not where the block stands.
- `[a*]:` commits as `a*:` does, and `$<x>=(a)? : b` and `$<x>=(a) : : b`
  parse: a sigil alias takes a `:` of its own.
- A counted or separated quantifier over a group with a code block, as in
  `[a { ... }]+ % ","`, is matched by the ordinary engine; a rewrite of its
  text, which lost the block, is gone.
