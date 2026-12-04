# A parse-time BEGIN runs over the unit's own variables, not copies

A top-level `BEGIN` of the program that reads or writes the unit's plain
variables has run at parse time since ADR-17558 §7.17, but over parse-time
**copies**. A later `BEGIN` of plain assignments wrote the copies' values
back into the unit's variables. A closure made over a copy would have kept
the copy, so any `BEGIN` that made one waited for the BEGIN-time prologue.

ADR-20166 slice 3 (#20166) gives the program a unit pad instead:

- Each plain top-level variable a parse-time `BEGIN` reaches gets its
  container in its static state: a Scalar cell holding `Any`, or an empty
  `Array` or `Hash`.
- The `BEGIN` runs against that container.
- The unit binds the variable to the same container where the `BEGIN` stood.

A closure the `BEGIN` makes over the variable therefore sees what the program
writes later. With `my $x; my @k; BEGIN { $x = 1; @k.push({ $x }) }; $x = 5;
say @k[0]()`, the closure gives `5`, and that `BEGIN` now runs at parse time,
as on rakudo.
