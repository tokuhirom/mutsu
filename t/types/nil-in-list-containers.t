use v6;
use Test;

plan 6;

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
