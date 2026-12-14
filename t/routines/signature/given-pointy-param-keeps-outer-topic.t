use Test;

# A pointy parameter on given/with leaves $_ at the enclosing topic (#22100).

plan 7;

{
    $_ = 1;
    my $seen;
    given 5 -> $x is copy { $seen = $_ }
    is $seen, 1, 'given -> $x is copy keeps the outer $_';
}

{
    $_ = 1;
    my ($seen, $p);
    given 5 -> int $x { $seen = $_; $p = $x }
    is $seen, 1, 'given -> int $x keeps the outer $_';
    is $p, 5, 'the native parameter is bound to the topic';
}

{
    $_ = 1;
    my ($seen, $a2, $b2);
    given (1, 2) -> ($a, $b) { $seen = $_; $a2 = $a; $b2 = $b }
    is $seen, 1, 'given -> ($a, $b) keeps the outer $_';
    is "$a2 $b2", '1 2', 'the destructured parameters are bound';
}

{
    $_ = 1;
    my $r;
    with 5 -> $x is copy { $x++; $r = "$_ $x" }
    is $r, '1 6', 'with -> $x is copy keeps the outer $_ and copies';
}

sub f {
    $_ = 1;
    my $seen;
    given 5 -> $x is copy { $seen = $_ }
    $seen
}
is f(), 1, 'inside a routine too';
