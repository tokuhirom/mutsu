use Test;

plan 15;

# A binding `@a := LIST` keeps the list it is given, while an assignment and an
# `Array` literal make an `Array` whose elements still come from the lazy list
# (ADR-19760 S3b). Each answer below is rakudo 2026.11's.

{
    my @b := (1..*).map(* + 1).cache;
    is @b.^name, 'List', 'a bound lazy .cache stays a List';
    is @b.gist, '(...)', '... and renders as a list';
    is @b[2], 4, '... and still indexes';
    ok @b.is-lazy, '... and stays lazy';
}
{
    my @s := (1, 2 ... *).list;
    is @s.^name, 'List', 'a bound lazy .list stays a List';
    is @s.gist, '(...)', '... and renders as a list';
}
{
    my @g := (gather { take 1; take 2 }).list;
    is @g.^name, 'List', 'a bound gather .list stays a List';
    is @g.gist, '(1 2)', '... and renders its elements';
}

# The destructuring staging temp is the RHS list; the `@` target is an Array.
{
    my ($x, @r) = 1..*;
    is $x, 1, 'the scalar target takes the first element';
    is @r.^name, 'Array', 'the array target is an Array';
    is @r.gist, '[...]', '... and stays lazy';
    is-deeply @r[0..2], (2, 3, 4), '... with the remaining elements';
}

# An Array literal with a slipped lazy part is an Array.
{
    my $a = [0, |(1 ... *)];
    is $a.WHICH.Str.substr(0, 6), 'Array|', 'its .WHICH is an Array identity';
    is $a.gist, '[...]', '... it renders as a lazy array';
    is-deeply $a[^4], (0, 1, 2, 3), '... and reads its elements in order';
}
