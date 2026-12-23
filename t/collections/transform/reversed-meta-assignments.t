use Test;

# Assignment through a reversed operator writes the operand on its right, and
# the zip, cross and hyper forms do the same to each pair (#23320).

plan 22;

{
    my $a = 2; 5 R-= $a;    is $a, -3, 'R-=';
    $a = 2; $a RR-= 5;      is $a, -3, 'RR-= is -=';
    $a = 2; 5 RRR-= $a;     is $a, -3, 'RRR-= is R-=';
    $a = 1; $a RR~= 2;      is $a, '12', 'RR~=';
    is (5 RR- 2), 3, 'RR- without the assignment';
}
{
    my @a = 1, 2;
    (5, 6) ZR-= @a;
    is-deeply @a, [-4, -4], 'ZR-=';
    @a = 1, 2;
    (5, 6) »R-=« @a;
    is-deeply @a, [-4, -4], '»R-=«';
    @a = 1, 2;
    (5, 6) Z»R-=« @a;
    is-deeply @a, [-4, -4], 'Z»R-=«';
    my $x = 1; my $y = 2;
    (5, 6) ZR-= ($x, $y);
    is "$x $y", '-4 -4', 'ZR-= into a list of variables';
}
{
    my @a = 3, 0;
    @a X[and]= 42;          is-deeply @a, [42, 0], 'X[and]=';
    @a = 3, 0;
    @a Z[and]= 42, 43;      is-deeply @a, [42, 0], 'Z[and]=';
    @a = 3, 0;
    @a X[or]= 42;           is-deeply @a, [3, 42], 'X[or]=';
    @a = 3, 0;
    @a X[+]= 1;             is-deeply @a, [4, 1], 'X[+]=';
    is-deeply (3 X[and] 42).List, (42,), 'X[and] without the assignment';
}

# A Junction is one operand, which takes the result; a hyper operator works on
# each of its states.
{
    my @a = 1, 2;
    my @b = 5, 6;
    (@a | @b) X+= 1;
    is @a.raku, '[any(3, 3)]', 'X+= through a Junction';
    is @b.raku, '[any(3, 3)]', '... to each of its arrays';
    @a = 1, 2;
    @b = 5, 6;
    (@a & @b) »+=» 1;
    is-deeply @a, [2, 3], '»+=» through a Junction';
    is-deeply @b, [6, 7], '... to each of its arrays';
}
{
    my @a = 1, 2;
    dies-ok { $(@a) X+= 1 }, 'an itemized array is one value, which has no container';
    is-deeply @a, [1, 2], '... and stays as it is';
    my $b = [1, 2];
    $b X+= 1;
    is-deeply $b, 3, 'a scalar variable that holds an array takes the sum';
    @a X+= 1;
    is-deeply @a, [2, 3], 'an array';
}
