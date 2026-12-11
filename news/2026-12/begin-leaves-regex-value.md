# A regex a parse-time BEGIN leaves survives the RakuAST frontend

`my $r = BEGIN rx/a/` died with `.AST does not yet support this construct:
literal Regex`. The `BEGIN` runs while the unit is parsed (ADR-20414). Its
value goes back into the tree as a literal, and the RakuAST frontend had no
node for a regex literal. rakudo keeps any value in a `RakuAST::Literal`.

The values a parse-time `BEGIN` leaves are already recorded
(`rakuast::begin_left`), so the frontend can carry the routines among them as
they are. Regexes are now recorded too, by the pattern handle every copy of
the value shares. Such a regex becomes a `RakuAST::Literal`, while a regex
that the parser itself folded into a literal stays a conversion gap. A
`constant` whose initializer uses a regex is now computed at parse time like
any other constant (`constant R = rx/a/`, `constant M = "abc" ~~ /b/`). It no
longer waits for the BEGIN-time prologue. Closes #20558.
