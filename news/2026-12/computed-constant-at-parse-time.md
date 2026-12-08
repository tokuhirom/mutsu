# A computed top-level constant is computed when the parser reaches it

A top-level term constant whose initializer is not a literal
(`constant SIX = 6 * 7`, `constant K = f()`) used to be computed by the
BEGIN-time prologue after the parse, which held every later `BEGIN` of the unit
in the prologue too. Its initializer now runs when the parser reaches the
declaration, as a value-form `BEGIN` does (ADR-20414), and as rakudo computes a
constant at compile time: the constant holds the value, and a later `BEGIN` runs
at parse time and reads it. An initializer that throws fails the compile, as on
rakudo.

A constant bound to a variable, a type alias, and a constant in a nested scope
or a package body still take the prologue path (a role body's value-form
`BEGIN` is #20555). A regex value a parse-time `BEGIN` or `constant` computes
now also round-trips through the RakuAST frontend (`my $r = BEGIN rx/a/` used to
fail the compile).
