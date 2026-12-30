# `fail` in a module's mainline, and code assertions in grammars

- A module whose mainline calls `fail` throws for the code that `require`s it, so
  `dies-ok { require Foo }` and a `CATCH` see it (Math::Sequences).
- `try require ::Foo::Bar` compiles when nothing declares the name: the module is
  looked for when it runs (Math::NIntegrate).
- `when ::($t) ~~ Foo { … }` in a `<?{ … }>` knows the types of the program
  (Data::Dump::Tree).
- `<?{ my $t = $0.subst(/x/):g; … }>` in a grammar was rewritten as if it were a
  call of a rule with arguments, and always failed.
- A `<?{ … }>` or a `try { … }` that ends in `say`, `put`, `print` or `note` is
  `True`, which these answer.
