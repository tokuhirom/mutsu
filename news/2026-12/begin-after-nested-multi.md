# A nested multi no longer holds every later BEGIN in the prologue

A `multi` candidate of a routine or a block gets no parse-time installation
stamp, so it was treated as a compile-time effect: every closed `BEGIN`
after it in the unit stayed in the BEGIN-time prologue. Such a candidate is
lexical to its scope. A `BEGIN` can reach it only by its name, and a
`BEGIN` that names it is kept anyway. So the candidate now holds back only
a later `use`, whose candidates must not rank ahead of it (ADR-17558 §7.6),
and a later `BEGIN` that does not name it runs at parse time, as on rakudo
(`sub s { multi g(Int $x) { 1 } }; BEGIN say "parse"`; ADR-20414, #20166).
