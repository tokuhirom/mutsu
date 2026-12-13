# `key => my $x` keeps the declared variable's container

A Pair built from an inline declaration, `'foo' => my $foo`, now holds the
declared variable's Scalar container, as `'foo' => $foo` already did. Binding to
the pair's value (`my $v := $p.value`, `%h{.key} := .value`) then aliases the
variable, and `$p.value.VAR` is a `Scalar`. Getopt::Long's
`get-options-from(@args, 'foo' => my $foo)` relies on this to store an option
into the caller's variable. Before this change the pair held a plain value, and
the later assignment died with "Cannot assign to an immutable value" (#21649).
