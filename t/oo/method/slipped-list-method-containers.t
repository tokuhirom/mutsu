use Test;

# A method of `(|@a)` hands out the containers of @a's elements.
my @methods =
    'List', 'list', 'Seq', 'Slip', 'cache', 'eager', 'reverse', 'rotate', 'rotate(1)',
    'flat', 'sort', 'head(2)', 'tail(2)', 'unique', 'squish', 'values', 'map({ $_ })';

plan 2 * @methods + 6;

for @methods -> $method {
    is EVAL('my @b = 3, 2; $_ = 0 for (|@b).' ~ $method ~ '; @b.join(",")'), '0,0',
        "a loop over (|\@b).$method writes the elements";
}
for @methods -> $method {
    my $code = 'my @b = 3, 2; my $l = (|@b).' ~ $method ~ '; $l[0] = 5; @b.sort.join(",")';
    ok EVAL($code) eq any('2,5', '3,5'), "a stored (|\@b).$method has the elements' containers";
}

{
    my $x = [3, 2];
    $_ = 0 for (|$x).List;
    is-deeply $x, [0, 0], 'an Array in a scalar';
    my %h = a => [3, 2];
    $_++ for (|%h<a>).reverse;
    is-deeply %h<a>, [4, 3], 'an Array in a hash';
}
{
    my @b = 3, 2;
    is (|@b).List.raku, '(3, 2)', 'the List shows the values';
    is (|@b).sort.raku, '(2, 3).Seq', 'so does a sorted one';
    my @c = (|@b).List;
    @c[0] = 9;
    is-deeply @b, [3, 2], 'an assigned array is a copy';
    my $l = (3, 2);
    dies-ok { $_ = 0 for (|$l).List }, 'the items of a List are values';
}
