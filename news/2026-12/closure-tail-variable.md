# Closures that end in one of their variables stay compiled

`-> $x { my $z = ...; $z > 3 ?? $z !! $x + 1 }` and `-> $x { my $y = ...; $y }`
hand out the variable itself, not its value. The compiled body of such a
closure stopped there on every call and was given up after eight. It now makes
the container and finishes.
