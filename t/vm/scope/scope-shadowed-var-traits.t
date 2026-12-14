use Test;

# An inner same-named `my $x` does not erase the outer variable's
# `is default(...)` or `is dynamic` (#22154, #22155).

plan 16;

sub peek-z { $CALLER::z }

{
    my $z is dynamic = 'dz';
    is peek-z(), 'dz', 'the dynamic is visible through CALLER';
    sub declares-z { my $z = 1; $z }
    declares-z();
    is peek-z(), 'dz', 'a sub declaring the name keeps the outer flag';
    { my $z = 'inner' }
    is peek-z(), 'dz', 'a bare block declaring the name keeps the outer flag';
    for ^2 { my $z = 'loop' }
    is peek-z(), 'dz', 'a loop body declaring the name keeps the outer flag';
    if True { my $z = 'if' }
    is peek-z(), 'dz', 'an if body declaring the name keeps the outer flag';
}

{
    my $z = 'plain';
    is (try peek-z()) // 'refused', 'refused', 'a plain variable still refuses CALLER access';
}

{
    my $z is dynamic = 'outer';
    my $seen;
    { my $z = 'inner'; $seen = (try peek-z()) // 'refused' }
    is $seen, 'refused', 'an inner plain shadow refuses CALLER access';
    is peek-z(), 'outer', 'the outer one is reachable again after the block';
}

{
    my $z is dynamic = 'outer';
    my $seen;
    { my $z is dynamic = 'inner'; $seen = peek-z() }
    is $seen, 'inner', 'an inner dynamic shadow is the one CALLER sees';
    is peek-z(), 'outer', 'and the outer one comes back after the block';
}

{
    my $e is default(7);
    for ^2 { my $e = 1 }
    $e = Nil;
    is $e, 7, 'a loop body declaration keeps the outer default';

    my $f is default(8);
    if True { my $f = 1 }
    $f = Nil;
    is $f, 8, 'an if body declaration keeps the outer default';

    my $g is default(9);
    while True { my $g = 1; last }
    $g = Nil;
    is $g, 9, 'a while body declaration keeps the outer default';

    my $h is default(10);
    for ^2 { my $h is default(3) = 1; $h = Nil; is-deeply $h, 3, 'the inner default applies inside' if $_ == 0 }
    $h = Nil;
    is $h, 10, 'an inner default does not outlive the body';

    my $k is default(11);
    { my $k = 1 }
    $k = Nil;
    is $k, 11, 'a bare block declaration keeps the outer default';
}
