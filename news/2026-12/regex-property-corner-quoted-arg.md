# A corner-quoted Unicode property argument matches

`<:Block(｢Basic Latin｣)>` never matched anything: the property argument
check stripped `"…"` and `'…'` quotes from the value but not the corner
brackets `｢…｣`, so it looked for a block literally named `｢Basic Latin｣`
(#21729). Rakudo treats all three as the same string.

SQL::Lexer builds its `ascii-digit` regex this way
(`<:N> & <:Block(｢Basic Latin｣)>`), so every number, date and time token in
that grammar failed to parse.
