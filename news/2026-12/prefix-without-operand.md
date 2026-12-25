# Errors for a prefix without operand, an open hash and a glued parenthesis

- `say + ;`, `(-)`, `my $x = ! ;` say "Prefix + requires an argument, but no
  valid term found." instead of listing every kind of term the parser knows.
- A hash that never closes (`say {a => 1`) says "Missing block".
- `1.2.3`, `'a'.3` and `$x.3` are "Malformed postfix call", an enum with both
  integers and strings as its values is a type error, and `$~nope` names no
  slang: all three before the program runs. They failed when the line was
  reached.
- `proceed` outside a `when` says "proceed without when clause"; it printed an
  empty error, and `try` did not catch it.
- A parameter with a parenthesis glued to its variable (`sub f(@($a, $b))`) is
  refused, as rakudo reserves it for shapes. `@ ($a, $b)`, with a space, is the
  subsignature.
