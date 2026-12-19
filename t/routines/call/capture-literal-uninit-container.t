use Test;

# `\($t)` keeps `$t`'s container even while `$t` is uninitialized (#22808).
# Each expectation is rakudo 2026.11's.

plan 5;

{
    my $t;
    my $c = \($t);
    $t = 5;
    is $c[0], 5, 'a later assignment shows through the Capture';
}
{
    my $t;
    my $c = \($t);
    $c[0] = 7;
    is $t, 7, 'writing through the Capture reaches the variable';
}
{
    my $t;
    my $c = \(:$t);
    $t = 5;
    is $c<t>, 5, 'a named argument keeps the container too';
}
{
    my ($a, $b);
    my $c = \($a, $b);
    $a = 1;
    is $c.raku, '\(1, Any)', 'each variable keeps its own container';
}
{
    sub f { my $t; \($t) }
    my $c1 = f;
    my $c2 = f;
    $c1[0] = 3;
    is $c2[0], Any, 'each call captures a fresh container';
}
