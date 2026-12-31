# Faster `my $c := $x` in an `nqp::while`

A `:=` declaration in the body of an `nqp::while` or `nqp::until` took the
general store from the second turn on, because its slot still held the binding
of the turn before. It now replaces it directly.

`(my $c := …)`, `(my @c := …)` and `(my ($a, $b) = …)` inside an expression now
declare their names in the scope around it. A block later in that expression
which declares the same name again wrote the outer variable.
