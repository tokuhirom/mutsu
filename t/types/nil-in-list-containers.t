use v6;
use Test;

plan 10;

# Nil assigned to an element of a List resets the container in it.

{
    my $s = 5;
    my $l = ($s, 2);
    $l[0] = Nil;
    is-deeply $s, Any, 'the variable in a List is reset';
    is-deeply $l[0], Any, '... and the List shows it';
}
{
    my $s = 5;
    my $l = (($s, 1), 2);
    $l[0][0] = Nil;
    is-deeply $s, Any, 'the variable in a nested List is reset';
}
{
    my @d is default(7) = 1, 2;
    @d.map({ $_ = Nil });
    is-deeply @d[0], 7, '.map resets an element to the default of its Array';
    is-deeply @d[1], 7, '... each of them';
}
{
    my @d = 1, 2;
    @d.map({ $_ = Nil });
    is-deeply @d, [Any, Any], '... and to Any without one';
}
{
    my @d is default(7) = 1, 2;
    my $l = (@d[4], 1);
    $l[0] = Nil;
    is-deeply @d[4], 7, 'a missing element in a List gets the default of its Array';
    my Int @i = 1, 2;
    my $k = (@i[2], 1);
    $k[0] = Nil;
    is-deeply @i[2], Int, '... or its element type';
}
{
    my @d is default(7) = 1, 2;
    @d[4] andthen { $_ = Nil };
    is-deeply @d[4], 7, 'the topic of andthen, for a missing element';
    my %h is default(7) = a => 1;
    %h<z> andthen { $_ = Nil };
    is-deeply %h, (my % is default(7) = a => 1, z => 7), '... of a hash';
}
