# Placeholders after their plain name, and named parameters of statement blocks

- A variable used before its placeholder in the same block is refused at
  compile time, as in Rakudo: `{ say @a; @^a }` is "not declared", and with an
  outer `@a` it is `X::Placeholder::NonPlaceholder`. A placeholder after
  `my @a` in its block is `X::Redeclaration`.
- `for 1, 2 -> $x, :$a = 5 { }` takes one element per iteration. It used to
  put the second element into `$a`.
- The block of `if`, `with`, `while`, `repeat`, `when` and the like gets no
  named arguments: `:$a = 4` has its default, and `:$a!` or `$:a` dies with
  "Required named parameter 'a' not passed". It used to get the condition.
- A variable a regex interpolates (`/$a/`) counts as a use of the outer
  variable, so a later `my $a` in the block is refused.
- `split(&g, "aDb")`, the sub with a named regex, splits by the regex as
  `"aDb".split(&g)` does. It used to take the regex for a string.
