# An invocant written as a type constrains the call

- `method m(Int: ) { }` refuses an invocant that is no `Int`, and
  `multi method m(Base:)` beside `multi method m(Derived:)` chooses the narrower
  one. mutsu dropped the type unless it had a `:D` or `:U`, and called the pair
  ambiguous (#23423).
- `:(Foo $x)` with an undeclared `Foo` is refused at compile time, and
  `anon Int $x` says `Cannot use 'anon' with variable declaration`.
- `method m(K $s: Mu $j)` binds a Junction argument whole; it was compared with
  the invocant's type and threaded.
