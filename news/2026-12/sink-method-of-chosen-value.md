# More statements run the `sink` method of their value

`S.new or 5;`, `1 && S.new;`, `S.new // 3;`, `try S.new;`, `do { S.new };`,
`await start { S.new };` and a call of a routine in a variable (`my &g = sub {
S.new }; g;`) now run the `sink` method of the object they answer, as in Rakudo.
A statement `COND ?? A !! B;` no longer sinks its value where the condition is
not a constant: Rakudo does not sink it either.
