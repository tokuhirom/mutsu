# String methods run the wrappers of a named regex

`.match(&g, :g)`, `.split(&g)`, `.comb(&g)`, `.subst(&g, ...)`,
`.contains(&g)`, `.trans(&g => ...)` and `when &g` run the wrappers of a regex
that was wrapped with `&g.wrap(...)`. The `split` sub takes a named regex as its
splitter; it left the text whole. The signature of a regex shows an untyped
parameter as `Mu $n`, and `Mu` as the invocant of a grammar's, as Rakudo
2026.11 does (#24241).
