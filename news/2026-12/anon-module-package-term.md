# Anonymous and term-position `module` / `package` declarators

`module { ... }` and `package { ... }` now parse, both as statements and as
terms, and a named `module M { ... }` / `package P { ... }` is accepted in term
position too. The term's value is the package type object, as in rakudo:
`say module { our $o = 1 }.^name` prints `<anon|1>`, `package { }.^name` prints
`<anon>`, and `my $m = module { our $p = 2 }; $m.WHO<$p>` reads `2`.
Previously each of these was a "Two terms in a row" or "Undeclared routine:
module" compile error (#21611).
