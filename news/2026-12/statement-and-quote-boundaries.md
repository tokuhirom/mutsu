# Spellings at the edge of a statement, a quote or a declaration

About 40 spellings that Rakudo compiles were refused, or parsed into a tree that
`.AST` could not show (#23648).

- A `subset` declaration ends at its `;`, so `my subset Foo of Int; .say;` no
  longer reads `.say` as a method call on the declaration.
- Terms after a block: `{ 1 } ... *`, `{ 1 }²`, `{ 1 }«a»`, `{ 1 }{1}`,
  `react { 1 }.a`, `BEGIN { 1 }()`, `anon class D { } + 1`.
- A backslash before white space (unspace) after a block and after `».`.
- `sub f(Str:$m)` declares a named parameter.
- `(my $x = q:to/E/) ~~ s/a/b/` finds the heredoc of the declaration.
- `RX=` and `RZ=` assign to their right side; `ZR=~=` compares.
- `m _a_`, `s.名.b.`, `q:v//`, `role R[True where { ... }]`,
  `-> True where 1 { }`, `«@a».abs()»`.
