# Unterminated quotes, two subs of one name, and `elsif my $x`

- `S/abc/d` and `tr/abc/d`, whose last `/` is missing, ran as if it were
  there; `q/abc`, `s/abc/d` and `s/abc` were read as divisions of undeclared
  routines. All of them are compile-time errors now, with Rakudo's messages.
- Two subs of one name in one scope are `X::Redeclaration` also when their
  bodies are the same or empty.
- A variable declared in the condition of an `elsif` is visible after the
  `if`, as one of the first condition is (#23520).
