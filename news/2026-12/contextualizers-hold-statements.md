# `@(...)`, `%(...)` and `&(...)` hold a statement sequence

`$(1; 2)` already ran its statements and gave the value of the last one. `@(1; 2)`,
`%(my $x = 1; a => $x)`, `@(if $c { 1, 2 })` and `@(1 if $c)` do the same now; they were syntax
errors or gave the wrong list. A contextualizer may follow another in front of parentheses or
brackets: `@$(1, 2)`, `%$(a => 1)`, `@$[1, 2]`.
