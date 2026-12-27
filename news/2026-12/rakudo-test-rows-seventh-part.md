# The string `/<$x>/` reads as a regex is checked, and more of rakudo's own tests

A string that `<$var>` or `<@var>` reads as regex source is now checked for
syntax errors. `my $x = "a **"; "foo" ~~ /<$x>/` matched nothing without a word;
it dies with "Quantifier quantifies nothing", as in rakudo. The report is the
one of a compile error, with the source of the regex and the place in it. The
refusal of code in such a string is reported the same way.

More differences that rakudo's own tests showed:

- `eq`, `lt` and the other string comparisons of an undefined value with a
  junction warn once for each eigenstate, and `~` warns once.
- `::?CLASS` outside a class is "No such symbol '::?CLASS'", also for
  `::?ROLE`.
- `say (my $v will begin { ... } = 5)` answers 5, and the variable stays
  declared after the statement.
- A `KEEP` or `UNDO` inside an expression reads the value of its block, so the
  last statement of the block raises no "Useless use" worry.
- A call that passes a role, an enum, a grammar or a class with parents to a
  parameter that never takes it is refused at compile time.
- `nextsame`, `callsame`, `nextcallee` and `lastcall` in a routine called as
  `$x.$code` or `@x>>.$code` find a dispatcher with nothing to defer to, instead of dying.
- `@a[(**, 1)]` dies: `**` is no position of a list of positions.
- `my $v; BEGIN { $v = 7 }; my $k = ($v = 5)` in a block leaves `$v` at 5. An
  assignment inside an expression did not count as a use of the variable, so
  the value of the `BEGIN` came back at the next one.
