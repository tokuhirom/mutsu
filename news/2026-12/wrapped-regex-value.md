# `.wrap` on a regex reaches `~~`, `.match`, `.subst` and the like

A wrapper put on a regex ran only where a pattern called the regex by name (`<g>`). It now also runs where the regex is used as a value: `$str ~~ &g`, `.match(&g)`, `.subst(&g, ...)`, `.comb`, `.split`, `.contains`, `.trans`, `.grep` and `when`. As in rakudo, it runs once per operation, with one argument: a cursor that has not started.

A regex literal held in a variable (`my $r = /a/; $r.wrap(...)`) can be wrapped too; that died with "No such method 'wrap'".

`.signature` of a regex now answers as current rakudo does: `token ($x) {...}` has `(Mu $:: Mu $x, *%_)`, also for a grammar's rule, and a literal `/a/` has `(;; Mu $)`.
