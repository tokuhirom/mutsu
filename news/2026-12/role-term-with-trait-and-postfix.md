### A role term with a trait takes a trailing postfix

`my role R is tr { has $.a }.new: a => 3` and `role R is tr { ... }.new(...)`
died with "Two terms in a row": the statement parser declines a role
declaration followed by a postfix, and the expression parser it falls back
to knew only a name and a block, not traits or `does` clauses. A named role
term now uses the statement parser's full header, and `my role ...` as a
term is lexical, as at statement position (#22065).
