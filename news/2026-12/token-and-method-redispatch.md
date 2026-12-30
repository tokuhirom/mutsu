# `callsame` between the tokens and methods of a grammar

- `grammar H is G { method a { …; callsame } }` overrides the token `a` of `G`:
  `<a>` calls the method, where it went on calling the token. So does a method
  named like a built-in rule (`alpha`, `ident`).
- `callsame` and `callwith` work in the code of a token (`{ … }`, `<?{ … }>`,
  `:my $x = …;`, `$( … )`, an argument of a subrule) and go on to the token or
  method it overrides, where they answered `Nil`.
- `self.G::a` and `<.H::a>` reach the rule or method of that grammar, and
  `method p { self.G::pair }` keeps the captures of `pair`.
- `self.alpha`, `self.ws` and the other built-in rules can be called as methods of
  a cursor: `method foo { self.alpha }`.
