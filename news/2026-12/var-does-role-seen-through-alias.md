# A role mixed into `.VAR` is seen through every alias

After `$x.VAR does R`, another name bound to the same container now sees the
role too, as in Rakudo: `my $y := $x; $y.VAR ~~ R` and a sigilless parameter
bound to `$x` (`sub g(\p) { p.VAR ~~ R }`) are True. Before, only the name
the role was applied through and closures over it saw it (#22983).
