# A nested `BEGIN { $x }` hands out the scope variable's static container at parse time

A value-form `BEGIN` nested in a routine or a block that ends with a variable
of a scope around it (`sub f { my $x; -> $y = BEGIN { $x } { $y } }`) used to
stay in the BEGIN-time prologue, and every later `BEGIN` of the unit with it
(ADR-17558 §7.1). It now runs at parse time (ADR-20414, #20166): its value is
the variable's parse-time copy, which is the static container rakudo hands
out. `(BEGIN { $x }).VAR.^name` is now `Scalar`, as on rakudo, where the
prologue gave a decontainerized copy.

The site keeps the container as a literal; the bindings the run left lift as
a statement-form `BEGIN`, so a write the `BEGIN` made is the variable's static
value and the scope's own variable is never rebound to the container.

`t/control/begin-prologue-nested-positions.t` keeps 4 BEGINs instead of 7;
the rest are BEGINs in regex code blocks.
