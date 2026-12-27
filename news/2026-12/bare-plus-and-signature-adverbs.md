# A bare `+` behind a type, and signatures written as adverbs

- `sub f(Int +) { }`: a bare `+`, the anonymous slurpy of the one-argument
  rule, may follow a type or a literal, and takes `where` and `is`. A candidate
  with a typed sigilless slurpy (`multi f(Int +x)`) is no longer passed over.
- Something that is no parameter is reported as Rakudo does: `sub f(Int *)` and
  `my ($x -)` are "Malformed parameter" behind the type or the variable, and
  `my (-> $x)` is "Malformed my".
- `$x:(3)`, `$x.foo:(3)`, `1 + 2:(3)` and `my &g:(Int $x)` are refused with
  "You can't adverb :(…)". Some of these ran with the signature as an argument,
  or without it. `my (&g:(Int $x))` is accepted.
- `(my ($x, ($y, $z))) = 1, 2, 3` assigns to the variables. It died with
  "Cannot modify an immutable value".
- `my $c where { … } = { … }; #= text` documents the block of the initializer.
