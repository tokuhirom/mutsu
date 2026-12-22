# More constructs rakudo parses (#22962, part 8)

More of the constructs in #22962 now parse, and run as they do in Rakudo
2026.11:

- `@a >>+<<< @b`, the hyper form of `+<` (a closing `<<` that runs into one
  more `<` closes a character later);
- `my $a = DOC BEGIN { 1 }`: a DOC phaser in expression position is `Nil`
  without `--doc`;
- `has $.a'b`: an apostrophe in an attribute name;
- `constant infix:<plus> = &infix:<+>`: a constant with an operator name,
  which (as in Rakudo) declares no operator;
- `require Foo:from<Perl5>`.
