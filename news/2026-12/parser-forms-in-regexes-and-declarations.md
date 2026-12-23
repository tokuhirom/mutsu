# More rakudo forms: regex variables, heredocs in closures, declarations as terms

The second part of the `mutsu-syntax` report (#23182). These lines ran in rakudo
and were refused by mutsu:

- `$.x`, `@.x`, `@^w` and `<$^w>` in a regex; a quantified separator written with
  a space (`\d+ % ',' *`); `$<x>=a ** 2?`; a quantified goal after `~`
- `"{q:to/E/}"`: a heredoc started in a closure of a string takes its body from
  the lines after the string
- `class D { } if 0`, `enum <a b> if 1`, `my ($x, $y) if 1`, `class D { } == 1`: a
  declaration is a term, and a modifier does not undo it
- `sub f(1 = 1)`, `sub f(1 where 1)`, `-> Int() +x { }`, `1.5. abs`,
  `my @z (|)= 1`, `import Module 'tag'`, `POST { } and EXPR`

Three gave wrong results:

- `qq[{ '}' }]` ended the closure at the quoted brace and stayed text.
- `(my $c := @b) = 1, 2` and `($c := @b) = 1, 2` died instead of assigning `@b`.
- `sub f(Int:D(Str) $x = "5")` was refused at compile time, though the default is
  coerced when it binds.

A parenthesized list of n elements was copied once per element while parsing, so
4,000 elements took seconds. It is linear now.

`self` is available in `$( )` and `<{ }>` interpolations of a grammar's rules, and
`Int() +x` coerces the list it collects.
