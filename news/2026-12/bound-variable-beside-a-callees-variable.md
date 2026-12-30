# A bound variable keeps its value when a callee has one of the same name

- `my $z := $p` in a routine no longer changes when the routine calls a sub that binds, stores or lends its own `$z`. The same holds for `my $z := 9` and `my $z := $q`.
