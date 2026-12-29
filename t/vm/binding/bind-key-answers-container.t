use v6;
use Test;

# `BIND-KEY` and `BIND-POS` answer the element's container (#25263).

plan 7;

{
    my %h;
    my $v = 3;
    is %h.BIND-KEY('a', $v).VAR.^name, 'Scalar', 'BIND-KEY of a variable answers its container';
    my $r := %h.BIND-KEY('b', $v);
    $r = 9;
    is $v, 9, 'a store in it reaches the variable';
    is %h<b>, 9, 'and the element';
    is %h.BIND-KEY('c', 4).VAR.^name, 'Int', 'a literal has none';
}
{
    my @a;
    my $v = 3;
    my $r := @a.BIND-POS(0, $v);
    $r = 5;
    is $v, 5, 'BIND-POS answers the container too';
    is-deeply @a, [5], 'which is the element';
    is @a.BIND-POS(1, 4), 4, 'a literal answers itself';
}
