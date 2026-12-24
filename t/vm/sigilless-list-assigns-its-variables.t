use Test;

# Assigning to a sigilless name bound to a list of variables assigns the
# variables (#23661). Rakudo agrees with every answer here.

plan 10;

{
    my ($p, $q) = 1, 2;
    my \t = ($p, $q);
    t = (3, 4);
    is "$p $q", '3 4', 'a list of scalars';
    is-deeply (t = (5, 6)).List, (5, 6), '... as an expression';
    is "$p $q", '5 6', '... which assigns too';
    t = (7, 8, 9);
    is "$p $q", '7 8', 'values left over are dropped';
}
{
    my ($p, $q) = 1, 2;
    sub f(\t) { t = (3, 4) }
    f(($p, $q));
    is "$p $q", '3 4', 'a sigilless parameter';
}
{
    my ($p, @q) = 1, 2;
    my \t = ($p, @q);
    t = 5, 6, 7;
    is-deeply @q, [6, 7], 'an array takes the rest';
}
{
    my ($p, $q) = 1, 2;
    my \t = ($p, $q);
    t = ($q, $p);
    is "$p $q", raku-swap(), 'the values are read as the assignment goes';
    sub raku-swap { my ($a, $b) = 1, 2; ($a, $b) = ($b, $a); "$a $b" }
}
{
    sub g { my $x = 1; my \t = ($x, my $y); t = 3, 4; $x + $y }
    is g(), 7, 'in a sub';
}
{
    my ($p, $q) = 1, 2;
    my \t = ($p, $q);
    my &assign = { t = (3, 4) };
    assign();
    is "$p $q", '3 4', 'in a closure';
}
{
    my \t = (1, 2);
    dies-ok { t = (3, 4) }, 'a list of values stays read-only';
}
