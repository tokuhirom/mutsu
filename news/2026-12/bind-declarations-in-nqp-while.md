# Faster `my $c := $x` in an `nqp::while`

A `:=` declaration in the body of an `nqp::while` or `nqp::until` took the
general store from the second turn on, because its slot still held the binding
of the turn before. It now replaces it directly.
