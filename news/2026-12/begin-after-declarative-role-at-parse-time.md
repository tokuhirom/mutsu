# A role the parse does not compose no longer holds later BEGINs in the prologue

A top-level role the parser could not compose at parse time (a parametric role, a
`my role`, a role that does another one) used to count as an effect of the
BEGIN-time prologue, so every later `BEGIN` of the unit stayed there too
(ADR-20414). Now only a compose a program can observe holds them back: a custom
HOW (`EXPORTHOW` declarator or a superseded `role`), a trait, or a role-body
statement that runs when a class composes the role. A class whose role argument
calls into the unit (`class C does R[f()]`) counts too, since rakudo evaluates it
in the class's compose, ahead of a later `BEGIN`.

So `role R[$x] { method m { $x } }; BEGIN say "begin"; 1 +;` prints `begin` before
reporting the syntax error, as on rakudo.
